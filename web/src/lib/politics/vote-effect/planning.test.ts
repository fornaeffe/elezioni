import { describe, expect, it } from 'vitest';
import { createVoteEffectRequest, createVoteEffectSnapshot } from './snapshot';
import { ceilVoteEffectIncrement, distributeVoteEffectIncrement, requireVoteEffectIncrement, VoteEffectPlanner } from './planning';
import { voteEffectFixture } from './vote-effect.fixture';
import type { VoteEffectBallotCounts, VoteEffectIncrement, VoteEffectRequest } from './types';

async function request(n = 1, increment: VoteEffectIncrement = { kind: 'automatic' }, joint = true) {
  const { scenario, domain, catalogue } = voteEffectFixture();
  const snapshot = await createVoteEffectSnapshot(scenario, domain, n);
  return createVoteEffectRequest(snapshot, catalogue, { id: 'test', owner: 'browser', increment,
    mode: joint ? 'joint' : 'camera', destinations: catalogue.destinations
      .filter(d => d.location.code === '01' && (joint || d.location.chamber === 'camera')).map(d => d.location) });
}
function counts(r: VoteEffectRequest, camera = 36000, senato = 18000): VoteEffectBallotCounts[] {
  return r.selection.destinations.flatMap(d => d.physical.map(p => ({ chamber: d.location.chamber,
    collegeId: p.collegeId, electors: 100000, validVotes: d.location.chamber === 'camera' ? camera : senato })));
}

describe('vote-effect common increment', () => {
  it.each([[0, 1], [0.1, 1], [1, 1], [1 + Number.EPSILON, 10], [2, 10], [10, 10],
    [10 + 2e-15, 100], [11, 100], [99, 100], [100, 100], [100.00000000000001, 1000], [101, 1000], [1e15, 1e15]])
  ('rounds scale %s upward to %s', (raw, expected) => expect(ceilVoteEffectIncrement(raw)).toBe(expected));
  it.each([0, -1, 0.1, 20, 200, NaN, Infinity, 1e16])('rejects manual increment %s', value => {
    expect(() => requireVoteEffectIncrement(value)).toThrow();
  });
  it.each([NaN, Infinity, -1, 1e16])('rejects invalid raw scale %s', value => {
    expect(() => ceilVoteEffectIncrement(value)).toThrow();
  });
  it('uses the requested N, pooled chamber quotient and one amount for both chambers', async () => {
    const r = await request(1000), planner = new VoteEffectPlanner(r);
    planner.observe({ simulation: 1, kind: 'available', ballots: counts(r) });
    for (let simulation = 2; simulation <= 1000; simulation++) planner.observe({ simulation, kind: 'unavailable' });
    expect(planner.finish()).toMatchObject({ status: 'ready', rawIncrement: 60, automaticIncrement: 100,
      increment: 100, reduced: false, coverage: { requested: 1000, available: 1, unavailable: 999 } });
  });
  it('distinguishes an exact power from an immediately larger rational scale', async () => {
    const r = await request(1000, { kind: 'automatic' }, false);
    for (const [validVotes, expectedPower] of [[6000, 10], [6001, 100]]) {
      const planner = new VoteEffectPlanner(r);
      planner.observe({ simulation: 1, kind: 'available', ballots: counts(r, validVotes) });
      for (let simulation = 2; simulation <= 1000; simulation++) planner.observe({ simulation, kind: 'unavailable' });
      expect(planner.finish()).toMatchObject({ automaticIncrement: expectedPower });
    }
  });
  it('reduces globally to the largest power below the tightest chamber/simulation cap', async () => {
    const r = await request(2), planner = new VoteEffectPlanner(r);
    planner.observe({ simulation: 2, kind: 'available', ballots: counts(r) });
    const constrained = counts(r); constrained[0] = { ...constrained[0], electors: 36080 };
    planner.observe({ simulation: 1, kind: 'available', ballots: constrained });
    expect(planner.finish()).toMatchObject({ status: 'ready', automaticIncrement: 100000,
      maximum: 80, increment: 10, reduced: true });
    expect(planner.finish()).toMatchObject({ limits: [
      { kind: 'electorate-capacity', simulation: 1, chamber: 'camera', maximum: 80 },
      { kind: 'valid-vote-share', simulation: 1, chamber: 'senato', maximum: 180 },
    ] });
  });
  it('keeps exact decimal percentage caps and does not silently clip manual choices', async () => {
    const r = await request(1, { kind: 'manual', votes: 100 }, false), planner = new VoteEffectPlanner(r);
    planner.observe({ simulation: 1, kind: 'available', ballots: counts(r, 2900) });
    expect(planner.finish()).toMatchObject({ status: 'blocked', reason: 'manual-increment-exceeds-limit', maximum: 29 });
    const automatic = new VoteEffectPlanner(await request(1, { kind: 'automatic' }, false));
    automatic.observe({ simulation: 1, kind: 'available', ballots: counts(r, 2900) });
    expect(automatic.finish()).toMatchObject({ status: 'ready', increment: 10 });
  });
  it.each([99, 100])('blocks when a percentage or electorate cap is below one (V=%s)', async valid => {
    const r = await request(1, { kind: 'automatic' }, false), planner = new VoteEffectPlanner(r);
    planner.observe({ simulation: 1, kind: 'available', ballots: counts(r, valid).map(c => ({ ...c, electors: 100 })) });
    expect(planner.finish()).toMatchObject({ status: 'blocked', reason: 'no-capacity', maximum: 0 });
  });
  it('does not make incomplete, duplicated or invalid inputs look like zero votes', async () => {
    const r = await request(2), planner = new VoteEffectPlanner(r);
    expect(() => planner.finish()).toThrow('every requested');
    expect(() => planner.observe({ simulation: 3, kind: 'unavailable' })).toThrow('outside');
    expect(() => planner.observe({ simulation: 1, kind: 'available', ballots: [] })).toThrow('lacks');
    expect(() => planner.observe({ simulation: 1, kind: 'available', ballots: [...counts(r), counts(r)[0]] })).toThrow('Duplicate');
    expect(() => planner.observe({ simulation: 1, kind: 'available', ballots: counts(r).map(c => ({ ...c, electors: 1 })) })).toThrow('exceed');
    planner.observe({ simulation: 1, kind: 'unavailable' });
    expect(() => planner.observe({ simulation: 1, kind: 'unavailable' })).toThrow('duplicate');
    planner.observe({ simulation: 2, kind: 'unavailable' });
    expect(planner.finish()).toEqual({ status: 'blocked', reason: 'no-generable-inputs',
      coverage: { requested: 2, available: 0, unavailable: 2 } });
  });
  it('produces the same plan under reordered observation commits', async () => {
    const r = await request(2), a = new VoteEffectPlanner(r), b = new VoteEffectPlanner(r);
    for (const simulation of [1, 2]) a.observe({ simulation, kind: 'available', ballots: counts(r) });
    for (const simulation of [2, 1]) b.observe({ simulation, kind: 'available', ballots: counts(r).reverse() });
    expect(b.finish()).toEqual(a.finish());
  });
});

describe('physical distribution of the common increment', () => {
  const { catalogue } = voteEffectFixture();
  const target = catalogue.destinations.find(d => d.location.code === 'P')!;
  const ballots = (e1: number, v1: number, e2: number, v2: number): VoteEffectBallotCounts[] => [
    { chamber: 'camera', collegeId: 'U1', electors: e1, validVotes: v1 },
    { chamber: 'camera', collegeId: 'U2', electors: e2, validVotes: v2 },
  ];
  it('saturates capacities before the remaining proportional allocation', () => {
    expect(distributeVoteEffectIncrement(target, ballots(1000, 999, 1000, 100), 100))
      .toEqual([{ collegeId: 'U1', votes: 1 }, { collegeId: 'U2', votes: 99 }]);
    expect(distributeVoteEffectIncrement(target, ballots(600, 0, 400, 0), 100))
      .toEqual([{ collegeId: 'U1', votes: 60 }, { collegeId: 'U2', votes: 40 }]);
  });
  it('breaks equal remainders by stable physical IDs without draws', () => {
    const input = ballots(1000, 0, 1000, 0), before = structuredClone(input);
    const result = distributeVoteEffectIncrement(target, input, 1);
    expect(result).toEqual([{ collegeId: 'U1', votes: 1 }, { collegeId: 'U2', votes: 0 }]);
    expect(distributeVoteEffectIncrement(target, [...input].reverse(), 1)).toEqual(result);
    expect(input).toEqual(before);
    expect(() => distributeVoteEffectIncrement(target, ballots(100, 100, 100, 100), 1)).toThrow('cannot receive');
    expect(() => distributeVoteEffectIncrement(target, [...input, { ...input[0], collegeId: 'P' }], 1)).toThrow('derived');
  });
  it('conserves the increment within every physical capacity across small exhaustive cases', () => {
    for (let a = 1; a <= 6; a++) for (let b = 1; b <= 6; b++) {
      for (let va = 0; va <= a; va++) for (let vb = 0; vb <= b; vb++) {
        const capacity = a - va + b - vb;
        for (const h of [1, 10]) if (capacity >= h) {
          const input = ballots(a, va, b, vb), result = distributeVoteEffectIncrement(target, input, h);
          expect(result.reduce((n, r) => n + r.votes, 0)).toBe(h);
          expect(result[0].votes).toBeLessThanOrEqual(a - va);
          expect(result[1].votes).toBeLessThanOrEqual(b - vb);
          expect(result.every(r => Number.isSafeInteger(r.votes) && r.votes >= 0)).toBe(true);
        }
      }
    }
  });
});
