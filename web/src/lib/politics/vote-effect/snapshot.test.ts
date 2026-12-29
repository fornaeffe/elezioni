import { describe, expect, it } from 'vitest';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { MAX_POLITICS_SIMULATIONS } from '../execution/simulation-limits';
import { createVoteEffectRequest, createVoteEffectSnapshot } from './snapshot';
import { requireVoteEffectLaw } from './registry';
import { voteEffectFixture } from './vote-effect.fixture';

describe('vote-effect scenario and request identity', () => {
  it.each([REFORM, ROSATELLUM] as const)('accepts both generators for %s without previous results', async law => {
    for (const model of ['M01', 'M02'] as const) {
      const { scenario, domain } = voteEffectFixture(law, model);
      const snapshot = await createVoteEffectSnapshot(scenario, domain, 1);
      expect(snapshot.scenario.execution.simulations).toBe(1);
      expect(requireVoteEffectLaw(snapshot.scenario).law).toBe(law);
      expect(scenario.execution.simulations).toBe(10);
    }
  });
  it('detaches and freezes the whole scenario, retains seeds and defaults to 1000', async () => {
    const { scenario, domain } = voteEffectFixture();
    const snapshot = await createVoteEffectSnapshot(scenario, domain);
    expect(snapshot.scenario.execution).toEqual({ ...scenario.execution, simulations: 1000 });
    scenario.subjects.lists[0].name = 'Changed draft';
    expect(snapshot.scenario.subjects.lists[0].name).toBe('Lista A');
    expect(Object.isFrozen(snapshot.scenario.subjects.lists[0])).toBe(true);
    expect(() => Object.assign(snapshot.scenario.execution, { simulations: 2 })).toThrow();
  });
  it.each([0, -1, 1.5, NaN, Infinity, MAX_POLITICS_SIMULATIONS + 1])('rejects invalid N=%s', async n => {
    const { scenario, domain } = voteEffectFixture();
    await expect(createVoteEffectSnapshot(scenario, domain, n)).rejects.toMatchObject({ code: 'VOTE_EFFECT_INVALID_SIMULATIONS' });
  });
  it('preserves active validation and exact dependency failures', async () => {
    const { scenario, domain } = voteEffectFixture();
    await expect(createVoteEffectSnapshot(scenario, { ...domain, availableAssets: [] }, 1)).rejects.toThrow('EXACT_DEPENDENCY_UNAVAILABLE');
    scenario.subjects.lists[0].coalitionId = 'unknown';
    await expect(createVoteEffectSnapshot(scenario, domain, 1)).rejects.toThrow('UNKNOWN_REFERENCE');
  });
  it('binds N, mode, increment, seeds and destination to stable content identity', async () => {
    const { scenario, domain, catalogue } = voteEffectFixture();
    const selected = catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location);
    const snapshot = await createVoteEffectSnapshot(scenario, domain, 2);
    const make = (increment = 10) => createVoteEffectRequest(snapshot, catalogue,
      { id: 'analysis', owner: 'browser', destinations: selected, increment: { kind: 'manual', votes: increment } });
    const first = await make();
    expect(first.selection.mode).toBe('joint');
    expect((await make()).key).toBe(first.key);
    expect((await make(100)).key).not.toBe(first.key);
    const differentN = await createVoteEffectSnapshot(scenario, domain, 3);
    expect(differentN.scenarioSha256).not.toBe(snapshot.scenarioSha256);
    scenario.execution.simulationSeed = 'another-seed';
    expect((await createVoteEffectSnapshot(scenario, domain, 2)).scenarioSha256).not.toBe(snapshot.scenarioSha256);
    const single = await createVoteEffectRequest(snapshot, catalogue,
      { id: 'single', owner: 'browser', mode: 'camera', destinations: selected.filter(l => l.chamber === 'camera') });
    expect(single.key).not.toBe(first.key);
    await expect(make(20)).rejects.toThrow('power of ten');
  });
  it('detaches request options before asynchronous fingerprinting', async () => {
    const { scenario, domain, catalogue } = voteEffectFixture();
    const snapshot = await createVoteEffectSnapshot(scenario, domain, 1);
    const options = { id: 'initial', owner: 'browser', destinations: catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location),
      increment: { kind: 'manual' as const, votes: 10 } };
    const pending = createVoteEffectRequest(snapshot, catalogue, options);
    options.id = 'changed'; options.increment.votes = 100;
    const result = await pending;
    expect(result.id).toBe('initial');
    expect(result.increment).toEqual({ kind: 'manual', votes: 10 });
    expect(result.key).toBe((await createVoteEffectRequest(snapshot, catalogue,
      { ...options, increment: { kind: 'manual', votes: 10 } })).key);
  });
});
