import { describe, expect, it } from 'vitest';
import { aggregateMajority, type MajorityCatalogue, type MajorityUnit } from './majority';
const unit = (id: string, coalition: string | null, mean: number, kind: MajorityUnit['kind'] = 'list'): MajorityUnit => ({ id, name: id, coalition, kind, means: { camera: mean, senato: mean / 2 }, minimum: false });
const cat = (units: MajorityUnit[], requested = 2): MajorityCatalogue => ({ units, requested, chambers: ['camera', 'senato'], seats: { camera: 392, senato: 196 }, coalitions: [] });
describe('majority accounting', () => {
    it('joins by simulation and uses exact group medians, not marginal probabilities', () => {
        const c = cat([unit('A', null, 200)]);
        const r = aggregateMajority(c, ['A', 'A'], (_, ch, sim) => ({ exact: ch === 'camera' ? (sim === 1 ? 197 : 196) : (sim === 1 ? 98 : 99), confirmed: 0 }));
        expect(r.chambers.map(x => [x.wins, x.median])).toEqual([[1, 196.5], [1, 98.5]]);
        expect(r.joint).toEqual({ wins: 0, losses: 2, unknown: 0 });
        expect(r.ids).toEqual(['A']);
    });
    it('keeps confirmed success, unknown, known failure and fixed seat thresholds distinct', () => {
        const r = aggregateMajority(cat([unit('A', null, 0)], 3), ['A'], (_, ch, sim) => sim === 1 ? { exact: null, confirmed: ch === 'camera' ? 197 : 99 } : sim === 2 ? { exact: null, confirmed: 0 } : { exact: 0, confirmed: 0 });
        expect(r.joint).toEqual({ wins: 1, losses: 1, unknown: 1 });
        expect(r.chambers[0]).toMatchObject({ threshold: 197, seats: 392, median: 0, exact: 1 });
        expect(() => aggregateMajority(cat([]), ['invalid'], () => ({ exact: 0, confirmed: 0 }))).toThrow();
    });
    it('requires all selected counts exact for the median and preserves a failed joint outcome', () => {
        const c = cat([unit('A', null, 0), unit('B', null, 0)]);
        const r = aggregateMajority(c, ['A', 'B'], (id, ch) => ch === 'senato' ? { exact: 0, confirmed: 0 } : { exact: id === 'A' ? 100 : null, confirmed: 100 });
        expect(r.chambers[0]).toMatchObject({ wins: 2, median: null, exact: 0 });
        expect(r.joint?.losses).toBe(2);
    });
});
