import { describe, expect, it } from 'vitest';
import { aggregateMajority, type MajorityCatalogue } from './majority';
import { searchMajorities, majorityFamilies, majorityProbabilityGain, parseMajorityLevels, proposalKey, type MajoritySamples, type MajoritySearchUpdate } from './majority-search';

function fixture(values: number[][], requested = values[0].length, single = false) {
    const catalogue: MajorityCatalogue = { requested, chambers: single ? ['camera'] : ['camera', 'senato'], seats: { camera: 20, senato: 10 },
        coalitions: [{ id: 'C', name: 'C' }, { id: 'D', name: 'D' }], units: values.map((v, i) => ({
            id: String(i), name: String(i), kind: 'list', coalition: i < 2 ? 'C' : i < 4 ? 'D' : null, minimum: false,
            means: { camera: v.reduce((a, b) => a + b, 0) / requested, senato: v.reduce((a, b) => a + Math.floor(b / 2), 0) / requested },
        })) };
    const samples: MajoritySamples = new Map(values.map((v, i) => [String(i), {
        camera: { confirmed: Float64Array.from(v), missing: new Uint8Array(requested) },
        senato: { confirmed: Float64Array.from(v, n => Math.floor(n / 2)), missing: new Uint8Array(requested) },
    }]));
    return { catalogue, samples };
}
describe('probabilistic minimal majority search', () => {
    it('matches an independent exhaustive oracle and certifies every streamed proposal', async () => {
        for (let seed = 1; seed <= 8; seed++) for (const respectCoalitions of [true, false]) {
            const values = Array.from({ length: 6 }, (_, u) => Array.from({ length: 12 }, (_, s) => (seed * 7 + u * 11 + s * (u + 1)) % 8));
            const { catalogue: c, samples } = fixture(values);
            const levels = [0.25, 0.5, 0.8, 1];
            const p = (mask: number) => Array.from({ length: c.requested }, (_, sim) => {
                const seats = values.filter((_, u) => mask & (1 << u));
                return Number(seats.reduce((n, v) => n + v[sim], 0) >= 11 && seats.reduce((n, v) => n + Math.floor(v[sim] / 2), 0) >= 6);
            }).reduce((a, b) => a + b, 0) / c.requested;
            const allowed = (mask: number) => {
                const selected = c.units.filter((_, i) => mask & (1 << i));
                if (!respectCoalitions || !selected.length || (selected[0].coalition && selected.every(u => u.coalition === selected[0].coalition))) return true;
                return selected.every(u => !u.coalition || c.units.every((v, i) => v.coalition !== u.coalition || Boolean(mask & (1 << i))));
            };
            const probabilities = Array.from({ length: 2 ** values.length }, (_, mask) => p(mask));
            const expected = new Map<string, number[]>();
            for (let mask = 1; mask < 2 ** values.length; mask++) {
                if (!allowed(mask)) continue;
                const ids = values.flatMap((_, u) => mask & (1 << u) ? [String(u)] : []);
                const proper = probabilities.flatMap((_, sub) => sub !== mask && (sub & mask) === sub && allowed(sub) ? [sub] : []);
                const minimal = levels.filter(q => probabilities[mask] >= q && proper.every(sub => probabilities[sub] < q));
                if (minimal.length) expected.set(proposalKey(ids), minimal);
            }
            const streamed: string[] = [];
            let checkpoints = 0;
            const r = await searchMajorities(c, samples, { levels, respectCoalitions, checkpoint: async () => { checkpoints++; }, onUpdate: update => {
                for (const proposal of update.proposals) {
                    const key = proposalKey(proposal.result.ids);
                    expect(proposal.levels).toEqual(expected.get(key)); streamed.push(key);
                }
            } });
            expect(new Map(r.proposals.map(p => [proposalKey(p.result.ids), p.levels]))).toEqual(expected);
            expect(new Set(streamed).size).toBe(streamed.length);
            expect(streamed).toHaveLength(expected.size);
            expect(r.status).toBe('complete'); expect(checkpoints).toBeGreaterThan(0);
            for (const proposal of r.proposals) expect(proposal.result).toEqual(aggregateMajority(c, proposal.result.ids, (id, ch, sim) => ({
                exact: samples.get(id)![ch]!.confirmed[sim - 1], confirmed: 0,
            })));
        }
    });
    it('finds cross-coalition splits, useful reinforcements, and no cosmetic supersets', async () => {
        // A alone wins 50%; B lifts it to 100%; C adds seats but never changes success.
        const { catalogue: c, samples } = fixture([[12, 12, 4, 4], [0, 0, 8, 8], [0, 0, 0, 0], [1, 1, 1, 1]], 4, true);
        const r = await searchMajorities(c, samples, { respectCoalitions: false });
        expect(r.proposals.map(p => p.result.ids)).toContainEqual(['0']);
        expect(r.proposals.map(p => p.result.ids)).toContainEqual(['0', '1']);
        expect(r.proposals.some(p => p.result.ids.includes('2') || p.result.ids.includes('3'))).toBe(false);
        const families = majorityFamilies(r.proposals);
        expect(families).toHaveLength(1);
        expect(families[0].extensions[0].levels).toEqual([0.8, 0.95]);
        expect(families[0].root.splitCoalitions).toEqual(['C']);
        const split = fixture([[6], [1], [6], [1]], 1, true);
        expect((await searchMajorities(split.catalogue, split.samples, { respectCoalitions: false })).proposals.map(p => p.result.ids)).toContainEqual(['0', '2']);
    });
    it('defaults to intact coalitions in mixed agreements and tests minimality on admissible subsets', async () => {
        const { catalogue: c, samples } = fixture([[6], [0], [6]], 1, true);
        c.units[2].coalition = null;
        const restricted = await searchMajorities(c, samples);
        expect(restricted.respectCoalitions).toBe(true);
        // The zero-seat member must remain part of the complete coalition block.
        expect(restricted.proposals.map(p => p.result.ids)).toEqual([['0', '1', '2']]);
        expect(restricted.proposals[0].removals.map(r => r.ids)).toEqual([['0', '1'], ['2']]);
        expect((await searchMajorities(c, samples, { respectCoalitions: false })).proposals.map(p => p.result.ids)).toEqual([['0', '2']]);
    });
    it('uses joint outcomes rather than means or marginal probabilities', async () => {
        const { catalogue: c, samples } = fixture([[12, 12, 0, 0]], 4);
        samples.get('0')!.senato!.confirmed = Float64Array.from([0, 0, 6, 6]);
        expect((await searchMajorities(c, samples)).proposals).toEqual([]);
        c.chambers = ['camera'];
        const r = await searchMajorities(c, samples);
        expect(c.units[0].means.camera).toBeLessThan(11);
        expect(r.proposals[0].levels).toEqual([0.5]);
        expect(r.proposals[0].result.joint).toBeNull();
    });
    it('never certifies minimality from a failed lower bound with unknown outcomes', async () => {
        const { catalogue: c, samples } = fixture([[6, 6], [6, 6]], 2, true);
        samples.get('0')!.camera!.missing.fill(1);
        // The pair is a confirmed win, but 0 might already win by itself.
        const r = await searchMajorities(c, samples);
        expect(r.proposals).toEqual([]); expect(r.uncertain).toBe(true);
        // Unknowns do not prevent proof when the remaining member has exact failure.
        samples.get('1')!.camera!.confirmed.fill(12);
        expect((await searchMajorities(c, samples)).proposals.map(p => p.result.ids)).toContainEqual(['1']);
    });
    it('keeps already published results on interruption and propagates other failures', async () => {
        const { catalogue: c, samples } = fixture([[12, 12], [0, 0]], 2, true);
        let stop = false;
        const updates: MajoritySearchUpdate[] = [];
        const r = await searchMajorities(c, samples, { onUpdate: u => { updates.push(u); if (u.proposals.length) stop = true; },
            checkpoint: async () => { if (stop) throw new DOMException('Stopped', 'AbortError'); } });
        expect(r.status).toBe('interrupted'); expect(r.proposals).toHaveLength(1);
        expect(updates.flatMap(u => u.proposals)).toEqual(r.proposals);
        await expect(searchMajorities(c, samples, { checkpoint: async () => { throw new Error('Failure'); } })).rejects.toThrow('Failure');
    });
    it('shows a shared extension once, with references from other roots', async () => {
        const { catalogue: c, samples } = fixture([[12, 0], [0, 12]], 2, true);
        const r = await searchMajorities(c, samples);
        const families = majorityFamilies(r.proposals);
        expect(families).toHaveLength(2);
        expect(families.flatMap(f => f.extensions)).toHaveLength(1);
        expect(families.flatMap(f => f.shared)).toHaveLength(1);
    });
    it('matches naive inclusion families for shuffled proposals with more than 64 distinct units', async () => {
        const { catalogue: c, samples } = fixture([[12]], 1, true);
        const base = (await searchMajorities(c, samples)).proposals[0];
        const sets = new Map<string, string[]>();
        for (let i = 0; i < 120; i++) {
            const ids = Array.from({ length: 75 }, (_, j) => String(j)).filter((_, j) => (j * 17 + i * 7) % (2 + i % 13) === 0);
            if (ids.length) sets.set(proposalKey(ids), ids);
        }
        const proposals = [...sets.values()].reverse().map(ids => ({ ...base, result: { ...base.result, ids } }));
        const subset = (a: typeof base, b: typeof base) => a.result.ids.length < b.result.ids.length && a.result.ids.every(id => b.result.ids.includes(id));
        const expected = proposals.filter(p => !proposals.some(other => subset(other, p))).map(root => ({ root, extensions: [] as typeof proposals, shared: [] as { proposal: typeof base; owner: typeof base }[] }));
        for (const p of proposals) {
            const parents = expected.filter(f => subset(f.root, p));
            if (!parents.length) continue;
            parents[0].extensions.push(p);
            for (const f of parents.slice(1)) f.shared.push({ proposal: p, owner: parents[0].root });
        }
        expect(majorityFamilies(proposals)).toEqual(expected);
    });
    it('flushes certified proposals still in the batch before reporting an operational error', async () => {
        const { catalogue: c, samples } = fixture([[12, 0], [0, 12]], 2, true);
        const streamed: string[] = []; let checkpoints = 0;
        await expect(searchMajorities(c, samples, { onUpdate: u => streamed.push(...u.proposals.map(p => proposalKey(p.result.ids))),
            checkpoint: async () => { if (++checkpoints === 2) throw new Error('Late failure'); } })).rejects.toThrow('Late failure');
        expect(streamed).toHaveLength(3);
    });
    it('validates, deduplicates and sorts configurable levels', () => {
        expect(parseMajorityLevels('95; 50; 80; 50; 99,5')).toEqual([0.5, 0.8, 0.95, 0.995]);
        for (const input of ['', '0', '-1', '101', 'NaN']) expect(() => parseMajorityLevels(input)).toThrow();
    });
    it('bounds probability gains without subtracting unrelated lower bounds', () => {
        expect(majorityProbabilityGain({ wins: 9, losses: 0, unknown: 1 }, { wins: 5, losses: 3, unknown: 2 }, 10)).toEqual({ lower: 0.9 - 0.7, upper: 0.5 });
    });
    it('streams before completion with 12 units and 1000 correlated synthetic runs', async () => {
        const { catalogue: c, samples } = fixture(Array.from({ length: 12 }, () => Array(1000).fill(0)), 1000);
        c.seats = { camera: 392, senato: 196 };
        for (let sim = 0; sim < c.requested; sim++) {
            const weights = c.units.map((_, u) => 1 + ((u * 11 + sim * (u + 1)) % 17));
            const total = weights.reduce((a, b) => a + b, 0);
            for (const ch of c.chambers) {
                const seats = weights.map(w => Math.floor(w * c.seats[ch]! / total));
                let remaining = c.seats[ch]! - seats.reduce((a, b) => a + b, 0);
                for (let u = 0; remaining; u = (u + 1) % seats.length) { seats[u]++; remaining--; }
                c.units.forEach((unit, u) => { samples.get(unit.id)![ch]!.confirmed[sim] = seats[u]; });
            }
        }
        for (const unit of c.units) for (const ch of c.chambers)
            unit.means[ch] = samples.get(unit.id)![ch]!.confirmed.reduce((a, b) => a + b, 0) / c.requested;
        const started = performance.now(); let firstProposalMs: number | null = null;
        const r = await searchMajorities(c, samples, { onUpdate: u => { if (firstProposalMs === null && u.proposals.length) firstProposalMs = performance.now() - started; } });
        const completedMs = performance.now() - started;
        expect(r.status).toBe('complete'); expect(r.proposals.length).toBeGreaterThan(20);
        expect(firstProposalMs).not.toBeNull(); expect(firstProposalMs!).toBeLessThan(completedMs);
        console.info(JSON.stringify({ fixture: 'majority-12-units-1000-runs', firstProposalMs, completedMs, found: r.proposals.length, evaluated: r.evaluated }));
    });
});
