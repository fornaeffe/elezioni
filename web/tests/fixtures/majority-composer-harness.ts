/** Synthetic UI fixture: the real result component and pure majority core,
 * with a controlled RPC boundary. No election preparation or fitting. */
import { mount } from 'svelte';
import '../../src/lib/ui/token.css';
import '../../src/lib/ui/base.css';
import Component from '../../src/lib/politics/PoliticsMajorityComposer.svelte';
import type { ResultServiceClient } from '../../src/lib/core/result-service-client';
import { aggregateMajority, suggestMajorities, type MajorityCatalogue } from '../../src/lib/politics/majority';
const catalogue: MajorityCatalogue = { requested: 1000, chambers: ['camera', 'senato'], seats: { camera: 392, senato: 196 }, coalitions: [{ id: 'c', name: 'Coalizione C' }], units: [
        { id: 'a', name: 'Lista A', coalition: 'c', kind: 'list', minimum: false, means: { camera: 120, senato: 60 } },
        { id: 'u', name: 'Uninominali di C', coalition: 'c', kind: 'uninominal', minimum: false, means: { camera: 80, senato: 40 } },
        { id: 'x', name: 'Lista autonoma X', coalition: null, kind: 'list', minimum: false, means: { camera: 200, senato: 100 } },
    ] };
const calls: {
    action: string;
    ids?: string[];
}[] = [];
Object.assign(window, { majorityCalls: calls });
const client = { call: async (action: string, fields: {
        majorityUnits?: string[];
    }) => {
        calls.push({ action, ids: fields.majorityUnits });
        await new Promise(resolve => setTimeout(resolve, fields.majorityUnits?.includes('a') ? 100 : 10));
        const calculate = (ids: string[]) => aggregateMajority(catalogue, ids, (id, ch) => ({ exact: catalogue.units.find(u => u.id === id)!.means[ch]!, confirmed: 0 }));
        if (action === 'statistics-majority-suggestions')
            return { catalogue, results: (await suggestMajorities(catalogue)).map(calculate), conservative: false };
        return fields.majorityUnits ? calculate(fields.majorityUnits) : catalogue;
    } } as unknown as ResultServiceClient;
mount(Component, { target: document.body, props: { client, resultId: 'synthetic', owner: 'fixture' } });
