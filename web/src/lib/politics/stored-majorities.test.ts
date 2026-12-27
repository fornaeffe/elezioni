import { describe, it, expect, vi } from 'vitest';
import { createDefaultCommonPoliticsScenario } from './scenario/defaults';
import { majoritySource, storedMajorities, storedMajoritySearch } from './stored-majorities';
import { emptySummary, type SeriesSummary, type StatisticsOverview } from '../results/statistics';
import { REFORM, ROSATELLUM } from './scenario/schema';
import type { StoredResult } from '../core/result-record-types';
const mocks = vi.hoisted(() => ({ reads: [] as string[], singleReads: [] as number[], overview: undefined as unknown, values: new Map<string, {
        simulation: number;
        y: number | null;
        confirmed: number;
    }[]>() }));
vi.mock('./reform-2026/stored-statistics', () => ({ ensureStatistics: async () => ({ overview: mocks.overview }) }));
vi.mock('../core/statistics-cache', () => ({
    samples: async function* (id: string, series: string) { mocks.reads.push(series); yield* mocks.values.get(series) ?? []; },
    statisticalSample: async (id: string, series: string, simulation: number) => {
        mocks.singleReads.push(simulation);
        return mocks.values.get(series)?.find(p => p.simulation === simulation);
    },
}));
function fixture(law = ROSATELLUM) {
    type Mutable<T> = T extends readonly (infer V)[] ? Mutable<V>[] : T extends object ? {
        -readonly [K in keyof T]: Mutable<T[K]>;
    } : T;
    const s = createDefaultCommonPoliticsScenario() as Mutable<ReturnType<typeof createDefaultCommonPoliticsScenario>>;
    s.subjects.lists = [{ ...s.subjects.lists[0], id: 'a', name: 'A', coalitionId: 'c' }, { ...s.subjects.lists[0], id: 'b', name: 'B', coalitionId: 'c' }, { ...s.subjects.lists[0], id: 'x', name: 'X', coalitionId: null }];
    s.subjects.coalitions = [{ id: 'c', name: 'C', color: '#112233', chambers: ['camera', 'senato'] }];
    s.lawSettings[law as typeof REFORM].filings = [];
    const series: SeriesSummary[] = [];
    for (const chamber of ['camera', 'senato'] as const)
        for (const [kind, owner, count] of [['list', 'list:a', 50], ['list', 'list:b', 40], ['list', 'list:x', 60], ['subject', 'list:x', 200], ['subject', 'coalition:c', 150]] as const) {
            const id = `${chamber}:${kind}:${owner}`;
            const row = { ...emptySummary({ id, chamber, kind, owner, college: null, territory: null, name: owner, color: '#112233', order: 0 }), electedKnown: 2, electedSum: count * 2, confirmed: count * 2 };
            series.push(row);
            mocks.values.set(id, [{ simulation: 1, y: count, confirmed: count }, { simulation: 2, y: count, confirmed: count }]);
        }
    const overview: StatisticsOverview = { requested: 2, saved: 2, legacy: false, series, colleges: [] };
    mocks.overview = overview;
    const record = { id: 'fixture', politics: { run: { executedScenario: s, execution: { scrutiny: { id: law, version: '1.0.0' } } } } } as unknown as StoredResult;
    return { s, overview, record };
}
describe('stored majority adapters', () => {
    it.each([REFORM, ROSATELLUM])('filters original simulation IDs for %s without scanning the archive', async law => {
        const { record } = fixture(law);
        const kind = law === REFORM ? 'list' : 'subject';
        for (const ch of ['camera', 'senato']) mocks.values.set(`${ch}:${kind}:list:x`, [
            { simulation: 1, y: 198, confirmed: 198 }, { simulation: 2, y: 12, confirmed: 12 },
        ]);
        mocks.reads = []; mocks.singleReads = [];
        const c = await storedMajorities(record, undefined, { simulation: 2 });
        expect(c).toMatchObject({ requested: 2, simulation: 2, units: expect.arrayContaining([
            expect.objectContaining({ id: 'list:x', observations: { camera: { exact: 12, confirmed: 12 }, senato: { exact: 12, confirmed: 12 } } }),
        ]) });
        const first = await storedMajorities(record, ['list:x'], { simulation: 1 });
        const second = await storedMajorities(record, ['list:x'], { simulation: 2 });
        expect(first).toMatchObject({ requested: 1, simulation: 1, joint: { wins: 1 }, chambers: [{ observation: { exact: 198 } }, { observation: { exact: 198 } }] });
        expect(second).toMatchObject({ requested: 1, simulation: 2, joint: { losses: 1 }, chambers: [{ observation: { exact: 12 } }, { observation: { exact: 12 } }] });
        const search = await storedMajoritySearch(record, { simulation: 1, levels: [0.5], checkpoint: async () => {} });
        expect(search.levels).toEqual([1]);
        expect(search.proposals.some(p => p.result.ids.length === 1 && p.result.ids[0] === 'list:x')).toBe(true);
        expect(search.proposals.every(p => p.result.simulation === 1 && p.result.joint?.wins === 1)).toBe(true);
        expect(mocks.reads).toEqual([]);
        expect(mocks.singleReads).toContain(1); expect(mocks.singleReads).toContain(2);
    });
    it('preserves confirmed minima, unknown differences and missing original IDs in single mode', async () => {
        const { record } = fixture();
        mocks.values.set('camera:subject:list:x', [{ simulation: 1, y: null, confirmed: 198 }]);
        mocks.values.set('camera:list:list:a', [{ simulation: 1, y: null, confirmed: 30 }]);
        const c = await storedMajorities(record, undefined, { simulation: 1 });
        expect(c).toMatchObject({ units: expect.arrayContaining([
            expect.objectContaining({ id: 'uninominal:c', observations: expect.objectContaining({ camera: { exact: null, confirmed: 0 } }) }),
        ]) });
        expect(await storedMajorities(record, ['list:x'], { simulation: 1 })).toMatchObject({ joint: { wins: 1 }, chambers: expect.arrayContaining([expect.objectContaining({ observation: { exact: null, confirmed: 198 }, wins: 1 })]) });
        expect(await storedMajorities(record, ['list:x'], { simulation: 2 })).toMatchObject({ joint: { unknown: 1 }, chambers: expect.arrayContaining([expect.objectContaining({ observation: { exact: null, confirmed: 0 }, unknown: 1 })]) });
        const search = await storedMajoritySearch(record, { simulation: 2, checkpoint: async () => {} });
        expect(search.uncertain).toBe(true);
        expect(search.proposals.some(p => p.result.ids.includes('list:x'))).toBe(false);
    });
    it.each([0, -1, 1.5, 3, NaN, Infinity])('rejects invalid simulation ID %s', async simulation => {
        const { record } = fixture();
        await expect(storedMajorities(record, undefined, { simulation: simulation })).rejects.toThrow('Invalid majority simulation ID');
        await expect(storedMajoritySearch(record, { simulation, checkpoint: async () => {} })).rejects.toThrow('Invalid majority simulation ID');
    });
    it('folds standalone support seats into one unit and keeps coalition uni disjoint', async () => {
        const { s, overview, record } = fixture();
        const source = majoritySource(s, ROSATELLUM, '1.0.0', overview);
        expect(source.catalogue.units.map(u => u.id)).toEqual(['list:a', 'list:b', 'list:x', 'uninominal:c']);
        expect(source.catalogue.units.find(u => u.id === 'list:x')?.means.camera).toBe(200);
        expect(source.catalogue.units.find(u => u.id === 'uninominal:c')?.means.camera).toBe(60);
        const r = await storedMajorities(record, ['list:x']);
        expect(r).toMatchObject({ chambers: [{ median: 200, wins: 2 }, { median: 200, wins: 2 }], joint: { wins: 2 } });
    });
    it('uses list affiliations for reform rather than supporting subject seats', () => {
        const { s, overview } = fixture(REFORM);
        expect(majoritySource(s, REFORM, '1.0.0', overview).catalogue.units.find(u => u.id === 'list:x')?.means.camera).toBe(60);
    });
    it('does not subtract incomplete lower bounds or turn missing observations into zeros', async () => {
        const { s, overview, record } = fixture();
        overview.series[0].electedKnown = 1;
        expect(majoritySource(s, ROSATELLUM, '1.0.0', overview).catalogue.units.find(u => u.id === 'uninominal:c')?.means.camera).toBeUndefined();
        mocks.values.set('camera:subject:list:x', []);
        const r = await storedMajorities(record, ['list:x']);
        expect(r).toMatchObject({ chambers: [{ median: null, unknown: 2 }, { median: 200, wins: 2 }] });
    });
    it('rejects unknown seat contracts and unit IDs', async () => {
        const { s, overview, record } = fixture();
        expect(() => majoritySource(s, REFORM, 'unknown', overview)).toThrow();
        await expect(storedMajorities(record, ['wrong'])).rejects.toThrow('Invalid majority unit');
    });
    it('uses certified absence for zero and suppresses joint statistics for a single renewal', async () => {
        const { s, overview, record } = fixture();
        s.renewal = 'camera';
        s.lawSettings[ROSATELLUM].filings = [{ listId: 'x', locations: [] }];
        const result = await storedMajorities(record, ['list:x']);
        expect(result).toMatchObject({ joint: null, chambers: [{ median: 0, losses: 2, exact: 2 }] });
        expect(majoritySource(s, ROSATELLUM, '1.0.0', overview).catalogue.chambers).toEqual(['camera']);
    });
    it('keeps unaffiliated winners available as an independent reform unit', () => {
        const { s, overview } = fixture(REFORM);
        overview.series.push({ ...overview.series[0], id: 'camera:unaffiliated', owner: 'unaffiliated', name: 'Unaffiliated' });
        const unit = majoritySource(s, REFORM, '1.0.0', overview).catalogue.units.find(u => u.id === 'unaffiliated');
        expect(unit).toMatchObject({ kind: 'unaffiliated', coalition: null, means: { camera: 50 } });
    });
    it('loads samples once per unit recipe instead of once per candidate', async () => {
        const { record } = fixture();
        mocks.reads = [];
        const r = await storedMajoritySearch(record, { checkpoint: async () => {} });
        expect(r.status).toBe('complete');
        expect(r.proposals.map(p => p.result.ids)).toContainEqual(['list:x']);
        // A/B are read both as standalone units and as terms of the coalition difference.
        expect(mocks.reads.filter(id => id === 'camera:list:list:a')).toHaveLength(2);
        expect(mocks.reads.filter(id => id === 'camera:subject:list:x')).toHaveLength(1);
        for (const p of r.proposals) expect(p.result).toEqual(await storedMajorities(record, p.result.ids));
    });
    it('returns an explicitly interrupted empty search if stopped during loading', async () => {
        const { record } = fixture();
        const r = await storedMajoritySearch(record, { checkpoint: async () => { throw new DOMException('Stopped', 'AbortError'); } });
        expect(r).toMatchObject({ status: 'interrupted', proposals: [], evaluated: 0 });
    });
});
