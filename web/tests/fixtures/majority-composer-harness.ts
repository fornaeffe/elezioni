/** Synthetic UI fixture: the real result component and pure majority core,
 * with a controlled RPC boundary. No election preparation or fitting. */
import { mount } from 'svelte';
import '../../src/lib/ui/token.css';
import '../../src/lib/ui/base.css';
import Component from '../../src/lib/politics/PoliticsParliament.svelte';
import type { ResultServiceClient } from '../../src/lib/core/result-service-client';
import { aggregateMajority, suggestMajorities, type MajorityCatalogue } from '../../src/lib/politics/majority';
import { emptySummary, type StatisticsOverview } from '../../src/lib/results/statistics';
const options = new URLSearchParams(location.search);
const isReform = options.has('reform');
const catalogue: MajorityCatalogue = { requested: 1000, chambers: options.has('single') ? ['senato'] : ['camera', 'senato'], seats: { camera: 392, senato: 196 }, coalitions: [{ id: 'c', name: 'Coalizione C' }], units: [
        { id: 'list:a', name: 'Lista A', coalition: 'c', kind: 'list', minimum: false, means: { camera: 120, senato: 60 } },
        { id: isReform ? 'list:b' : 'uninominal:c', name: isReform ? 'Lista B' : 'Uninominali di C', coalition: 'c', kind: isReform ? 'list' : 'uninominal', minimum: false, means: { camera: 80, senato: 40 } },
        { id: 'list:x', name: 'Lista autonoma X', coalition: null, kind: 'list', minimum: false, means: { camera: 200, senato: 100 } },
        { id: 'list:zero', name: 'Lista senza eletti', coalition: null, kind: 'list', minimum: false, means: { camera: 0, senato: 0 } },
        { id: 'list:missing', name: 'Lista con dati mancanti', coalition: null, kind: 'list', minimum: true, means: {} },
        ...(isReform ? [{ id: 'unaffiliated', name: 'Senza affiliazione dichiarata', coalition: null, kind: 'unaffiliated' as const, minimum: false, means: { camera: 2, senato: 1 } }] : []),
    ] };
const overview: StatisticsOverview = { requested: 1000, saved: 1000, legacy: false, colleges: [], series:
    catalogue.chambers.flatMap(chamber => [
        ...catalogue.units.filter(u => u.kind !== 'uninominal').map((u, order) => ({
            ...emptySummary({ id: `${chamber}:${u.id}`, chamber, kind: 'list', owner: u.id, college: null, territory: null, name: u.name,
                color: ['#c24136', '#3478bf', '#487a36', '#663399', '#715522'][order % 5], order }),
            electedKnown: 1000, electedSum: (u.means[chamber] ?? 0) * 1000,
        })),
        // Entitlement totals deliberately differ from the final affiliations.
        { ...emptySummary({ id: `${chamber}:coalition:c`, chamber, kind: 'subject', owner: 'coalition:c', college: null, territory: null, name: 'Coalizione C', color: '#b12529', order: 0 }), electedKnown: 1000, electedSum: 250000 },
    ]) };
const calls: {
    action: string;
    ids?: string[];
}[] = [];
Object.assign(window, { majorityCalls: calls });
const client = { call: async (action: string, fields: {
        majorityUnits?: string[];
    }) => {
        calls.push({ action, ids: fields.majorityUnits });
        await new Promise(resolve => setTimeout(resolve, fields.majorityUnits?.includes('list:a') ? 100 : 10));
        if (options.has('catalogueError') && action === 'statistics-majority' && !fields.majorityUnits) throw new Error('Controlled catalogue failure');
        if (options.has('resultError') && fields.majorityUnits) throw new Error('Controlled aggregation failure');
        if (options.has('suggestionsError') && action === 'statistics-majority-suggestions') throw new Error('Controlled suggestions failure');
        const calculate = (ids: string[]) => aggregateMajority(catalogue, ids, (id, ch) => ({ exact: catalogue.units.find(u => u.id === id)!.means[ch] ?? null, confirmed: 0 }));
        if (action === 'statistics-majority-suggestions')
            return { catalogue, results: (await suggestMajorities(catalogue)).map(calculate), conservative: false };
        return fields.majorityUnits ? calculate(fields.majorityUnits) : catalogue;
    } } as unknown as ResultServiceClient;
mount(Component, { target: document.body, props: { client, resultId: 'synthetic', owner: 'fixture', overview, isReform } });
