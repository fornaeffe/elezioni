import { describe, expect, it } from 'vitest';
import { aggregateMajority, suggestMajorities, type MajorityCatalogue, type MajorityUnit } from './majority';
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
describe('majority proposals', () => {
    it('matches an independent exhaustive oracle including special pairs and whole coalitions', async () => {
        for (let seed = 1; seed <= 12; seed++) {
            const units = [unit('a', 'C', seed * 7), unit('b', 'C', 90), unit('uni', 'C', 35, 'uninominal'), unit('d', 'D', 60), unit('e', 'D', 50), unit('x', null, 130), unit('none', null, 2, 'unaffiliated')];
            const c = cat(units), expected: {
                ids: string[];
                score: number;
            }[] = [];
            for (let bits = 1; bits < 2 ** units.length; bits++) {
                const group = units.filter((_, i) => bits & (1 << i)), n = group.length;
                const same = group[0].coalition !== null && group.every(u => u.coalition === group[0].coalition);
                const whole = group.every(u => !u.coalition || units.filter(v => v.coalition === u.coalition).every(v => group.includes(v)));
                const allowed = n === 1 ? group[0].kind === 'list' : n === 2 ? same || group.every(u => !u.coalition && u.kind === 'list') : same || whole;
                const camera = group.reduce((n, u) => n + u.means.camera!, 0), senato = group.reduce((n, u) => n + u.means.senato!, 0);
                if (allowed && camera >= 197 && senato >= 99)
                    expected.push({ ids: group.map(u => u.id).sort(), score: camera + senato });
            }
            expected.sort((a, b) => a.ids.length - b.ids.length || b.score - a.score || (a.ids.join('\0') < b.ids.join('\0') ? -1 : 1));
            expect(await suggestMajorities(c)).toEqual(expected.slice(0, 20).map(r => r.ids));
        }
    });
    it('returns the best twenty in a class, not the first twenty visited', async () => {
        const c = cat(Array.from({ length: 15 }, (_, i) => unit(String(i).padStart(2, '0'), null, 110 + i)));
        const r = await suggestMajorities(c);
        expect(r).toHaveLength(20);
        expect(r[0]).toEqual(['13', '14']);
        expect(r.every(ids => ids.length === 2)).toBe(true);
    });
    it('supports cancellation and returns no padding when no means reach the thresholds', async () => {
        await expect(suggestMajorities(cat([unit('A', null, 250)]), async () => { throw new Error('cancelled'); })).rejects.toThrow('cancelled');
        expect(await suggestMajorities(cat([unit('A', null, 1)]))).toEqual([]);
    });
});
