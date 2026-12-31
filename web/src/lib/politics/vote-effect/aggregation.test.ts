import { describe, expect, it } from 'vitest';
import { voteEffectFixture } from './vote-effect.fixture';
import { createVoteEffectRequest, createVoteEffectSnapshot } from './snapshot';
import { createVoteEffectResultLayout, voteEffectDifferences, VoteEffectAccumulator } from './aggregation';
import { voteEffectPerVote, voteEffectScores } from './presentation';
import type { VoteEffectBounds, VoteEffectDeltaBatch } from './types';

async function fixture(n = 5) {
  const { scenario, domain, catalogue } = voteEffectFixture();
  scenario.lawSettings[scenario.selection.scrutiny.id].filings[1].locations = [...scenario.lawSettings[scenario.selection.scrutiny.id].filings[0].locations];
  const analysis = await createVoteEffectRequest(await createVoteEffectSnapshot(scenario, domain, n), catalogue,
    { id: 'stats', owner: 'browser', destinations: catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location) });
  const layout = createVoteEffectResultLayout(analysis, { camera: 6, senato: 3 });
  const at = (scope: string, unit = 'list:a') => layout.cells.findIndex(c => layout.scopes[c.scope].id === scope && layout.units[c.unit].id === unit);
  const zero = () => layout.cells.map(() => ({ lower: 0, upper: 0 }));
  const batch = (simulation: number, a: VoteEffectBounds, b: VoteEffectBounds = { lower: 0, upper: 0 }): VoteEffectDeltaBatch => {
    const differences = zero(); differences[at('national:total')] = a; differences[at('national:total', 'list:b')] = b;
    return { simulation, layoutKey: layout.key, alternatives: [
      { listId: 'a', differences }, { listId: 'b', differences: zero() },
    ] };
  };
  return { analysis, layout, at, batch, zero };
}

describe('paired vote-effect differences and the three measures', () => {
  it('uses only the renewed chamber for a single-renewal layout', async () => {
    const { scenario, domain, catalogue } = voteEffectFixture();
    scenario.renewal = 'camera';
    const analysis = await createVoteEffectRequest(await createVoteEffectSnapshot(scenario, domain, 1), catalogue,
      { id: 'single', owner: 'browser', destinations: catalogue.destinations.filter(d => d.location.code === '01' && d.location.chamber === 'camera').map(d => d.location) });
    const layout = createVoteEffectResultLayout(analysis, { camera: 6 });
    expect(layout.scopes.every(s => s.chambers.length === 1 && s.chambers[0] === 'camera')).toBe(true);
    expect(layout.cells.every(c => c.capacity === 6)).toBe(true);
    expect(() => createVoteEffectResultLayout(analysis, { camera: 6, senato: 3 })).toThrow('exactly the renewed');
  });
  it('calculates signs after combining the two chambers in the same simulation', async () => {
    const { layout, at, zero } = await fixture();
    const before = zero(), after = zero();
    for (const [scope, a, b] of [['national:camera', 3, 4], ['national:senato', 1, 0], ['national:total', 4, 4]] as const) {
      before[at(scope)] = { lower: a, upper: a }; after[at(scope)] = { lower: b, upper: b };
    }
    const base = { layoutKey: layout.key, simulation: 1, bounds: before };
    const counter = { layoutKey: layout.key, simulation: 1, bounds: after };
    const differences = voteEffectDifferences(layout, base, counter);
    expect(differences[at('national:camera')]).toEqual({ lower: 1, upper: 1 });
    expect(differences[at('national:senato')]).toEqual({ lower: -1, upper: -1 });
    expect(differences[at('national:total')]).toEqual({ lower: 0, upper: 0 });
    expect(() => voteEffectDifferences(layout, base, { ...counter, simulation: 2 })).toThrow('same simulation');
    expect(base.bounds).toEqual(before);
  });
  it('distinguishes gains, losses and multi-seat means without conditioning on changes', async () => {
    const { analysis, layout, at, batch } = await fixture(), accumulator = new VoteEffectAccumulator(analysis, layout, 10);
    for (const [i, d] of [2, 1, 0, -1, 0].entries())
      accumulator.observe(batch(i + 1, { lower: d, upper: d }, { lower: -d, upper: -d }));
    const statistics = accumulator.statistics(), a = statistics.alternatives[0].measures[at('national:total')];
    expect(a).toEqual({ positive: { lower: 0.4, upper: 0.4, events: 2, unknown: 0 },
      negative: { lower: 0.2, upper: 0.2, events: 1, unknown: 0 }, mean: { lower: 0.4, upper: 0.4 }, exactPairs: 5 });
    expect(voteEffectPerVote(a.mean, 10)).toEqual({ lower: 0.04, upper: 0.04 });
    expect(voteEffectScores(layout, statistics, { 'list:a': 2, 'list:b': -2 })[0])
      .toEqual({ listId: 'a', score: { lower: 160000, upper: 160000 } });
    expect(voteEffectScores(layout, statistics, {}).every(s => s.score.lower === 0 && s.score.upper === 0)).toBe(true);
    expect(() => voteEffectScores(layout, statistics, { invented: 1 })).toThrow('declared disjoint');
    expect(() => voteEffectScores(layout, statistics, { 'list:a': 2.5 })).toThrow('weights');
  });
  it('keeps requested N, certified event bounds and conservative means with missing outcomes', async () => {
    const { analysis, layout, at, batch } = await fixture(), accumulator = new VoteEffectAccumulator(analysis, layout, 10);
    accumulator.observe(batch(1, { lower: 1, upper: 2 }));
    accumulator.observe(batch(2, { lower: -1, upper: 1 }));
    const statistics = accumulator.statistics(), a = statistics.alternatives[0].measures[at('national:total')];
    expect(statistics).toMatchObject({ requested: 5, processed: 2 });
    expect(a.positive).toEqual({ lower: 0.2, upper: 1, events: 1, unknown: 4 });
    expect(a.negative).toEqual({ lower: 0, upper: 0.8, events: 0, unknown: 4 });
    expect(a.mean).toEqual({ lower: -5.4, upper: 6 });
    expect(a.exactPairs).toBe(0);
    expect(voteEffectScores(layout, statistics, { 'list:a': -2 })[0].score)
      .toEqual({ lower: -1200000, upper: 1080000 });
  });
  it.each([4, 5])('retains a useful result with only %s observed events', async events => {
    const { analysis, layout, at, batch } = await fixture(1000), accumulator = new VoteEffectAccumulator(analysis, layout, 10);
    for (let simulation = 1; simulation <= 1000; simulation++) {
      const d = simulation <= events ? 1 : 0;
      accumulator.observe(batch(simulation, { lower: d, upper: d }));
    }
    const result = accumulator.statistics();
    expect(result.alternatives[0].measures[at('national:total')].positive)
      .toEqual({ lower: events / 1000, upper: events / 1000, events, unknown: 0 });
    expect(voteEffectScores(layout, result, { 'list:a': 1 })[0].score.lower).toBe(events * 100);
  });
  it('commits all alternatives atomically and prevents duplicated IDs or layout mixes', async () => {
    const { analysis, layout, batch } = await fixture(), accumulator = new VoteEffectAccumulator(analysis, layout, 10);
    const valid = batch(1, { lower: 1, upper: 1 });
    expect(() => accumulator.observe({ ...valid, alternatives: valid.alternatives.slice(0, 1) })).toThrow('incompatible');
    expect(accumulator.statistics().processed).toBe(0);
    const invalid = structuredClone(valid);
    (invalid.alternatives[1].differences as VoteEffectBounds[])[0] = { lower: -100, upper: 0 };
    expect(() => accumulator.observe(invalid)).toThrow('bounds');
    expect(accumulator.statistics().processed).toBe(0);
    accumulator.observe(valid);
    expect(() => accumulator.observe(valid)).toThrow('Duplicate');
    expect(() => accumulator.observe({ ...batch(2, { lower: 0, upper: 0 }), layoutKey: 'other' })).toThrow('incompatible');
    const a = new VoteEffectAccumulator(analysis, layout, 10), b = new VoteEffectAccumulator(analysis, layout, 10);
    for (const simulation of [1, 2]) a.observe(batch(simulation, { lower: 1, upper: 1 }));
    for (const simulation of [2, 1]) b.observe({ ...batch(simulation, { lower: 1, upper: 1 }),
      alternatives: [...batch(simulation, { lower: 1, upper: 1 }).alternatives].reverse() });
    expect(a.statistics()).toEqual(b.statistics());
  });
});
