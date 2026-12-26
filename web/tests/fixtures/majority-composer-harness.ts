/** Synthetic UI fixture: the real result component and pure majority core,
 * with a controlled RPC boundary. No election preparation or fitting. */
import { mount } from 'svelte';
import '../../src/lib/ui/token.css';
import '../../src/lib/ui/base.css';
import Component from '../../src/lib/politics/PoliticsParliament.svelte';
import type { ResultServiceClient } from '../../src/lib/core/result-service-client';
import { aggregateMajority, type MajorityCatalogue } from '../../src/lib/politics/majority';
import { searchMajorities, type MajoritySamples, type MajoritySearchListener } from '../../src/lib/politics/majority-search';
import { emptySummary, type StatisticsOverview } from '../../src/lib/results/statistics';
import { denseMajorityFamilies } from './majority-dense-families';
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
if (options.has('many') || options.has('denseShared')) {
    catalogue.requested = options.has('denseShared') ? 1000 : 1; catalogue.coalitions = [];
    catalogue.units = Array.from({ length: options.has('denseShared') ? 16 : 12 }, (_, i) => ({ id: `list:unit${i}`, name: `Lista ${i}`, coalition: null, kind: 'list', minimum: false, means: { camera: 40, senato: 20 } }));
}
if (options.has('coalitionConstraint')) catalogue.units.find(u => u.id === 'list:x')!.means = { camera: 90, senato: 45 };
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
const jobs = new Map<string, AbortController>();
let release = () => {};
const client = { call: async (action: string, fields: {
        majorityUnits?: string[]; majorityJob?: string;
    }) => {
        calls.push({ action, ids: fields.majorityUnits });
        await new Promise(resolve => setTimeout(resolve, fields.majorityUnits?.includes('list:a') ? 100 : 10));
        if (options.has('catalogueError') && action === 'statistics-majority' && !fields.majorityUnits) throw new Error('Controlled catalogue failure');
        if (options.has('resultError') && fields.majorityUnits) throw new Error('Controlled aggregation failure');
        if (options.has('suggestionsError') && action === 'statistics-majority-suggestions') throw new Error('Controlled suggestions failure');
        if (action === 'statistics-majority-cancel') { jobs.get(fields.majorityJob!)?.abort(); release(); return null; }
        const calculate = (ids: string[]) => aggregateMajority(catalogue, ids, (id, ch) => ({ exact: catalogue.units.find(u => u.id === id)!.means[ch] ?? null, confirmed: 0 }));
        return fields.majorityUnits ? calculate(fields.majorityUnits) : catalogue;
    }, searchMajorities: async (fields: { majorityJob: string; majorityLevels: number[]; majorityRespectCoalitions?: boolean }, onUpdate: MajoritySearchListener) => {
        calls.push({ action: 'statistics-majority-suggestions' });
        if (options.has('suggestionsError')) throw new Error('Controlled suggestions failure');
        if (options.has('denseShared')) {
            const proposals = denseMajorityFamilies(catalogue);
            for (let at = 0; at < proposals.length; at += 250) {
                onUpdate({ phase: 'searching', evaluated: 100 + at, found: Math.min(at + 250, proposals.length), proposals: proposals.slice(at, at + 250) });
                await new Promise(resolve => setTimeout(resolve, 0));
            }
            return { catalogue, levels: fields.majorityLevels, respectCoalitions: fields.majorityRespectCoalitions ?? true, proposals, evaluated: 10000, status: 'complete', uncertain: false };
        }
        const controller = new AbortController(); jobs.set(fields.majorityJob, controller);
        const samples: MajoritySamples = new Map(catalogue.units.map(u => [u.id, Object.fromEntries(catalogue.chambers.map(ch => [ch, {
            confirmed: new Float64Array(catalogue.requested).fill(u.means[ch] ?? 0),
            missing: new Uint8Array(catalogue.requested).fill(u.means[ch] === undefined ? 1 : 0),
        }]))]));
        if (options.has('families')) for (const [id, byCh] of samples) for (const ch of catalogue.chambers) {
            const scale = ch === 'camera' ? 1 : 0.5;
            byCh[ch]!.confirmed = Float64Array.from({ length: catalogue.requested }, (_, sim) => scale * (
                id === 'list:a' ? (sim < 500 ? 200 : 80) : id === 'uninominal:c' ? (sim < 500 ? 0 : 120) : 0));
        }
        let hold: Promise<void> | undefined, sent = false;
        Object.assign(window, { releaseMajoritySearch: () => release() });
        try { return await searchMajorities(catalogue, samples, { levels: fields.majorityLevels, respectCoalitions: fields.majorityRespectCoalitions, onUpdate: update => {
            onUpdate(update);
            if (update.proposals.length && !sent) {
                sent = true;
                if (options.has('progressive')) hold = new Promise(resolve => { release = () => { hold = undefined; resolve(); }; });
            }
        }, checkpoint: async () => {
            await new Promise(resolve => setTimeout(resolve, 0));
            if (hold) await hold;
            controller.signal.throwIfAborted();
            if (sent && options.has('lateError')) throw new Error('Controlled late search failure');
        } }); } finally { jobs.delete(fields.majorityJob); }
    } } as unknown as ResultServiceClient;
mount(Component, { target: document.body, props: { client, resultId: 'synthetic', owner: 'fixture', overview, isReform } });
