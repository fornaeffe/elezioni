import { describe, expect, it } from 'vitest';
import { commonPoliticsFixture } from '../../../../tests/fixtures/common-politics-input';
import { preparePoliticsExecution, PoliticsPreparationCache, type PreparedPoliticsExecution } from '../execution/prepare';
import { createPoliticsComputePacket } from '../execution/compute-packet';
import { checkpointStates, executionCheckpoint } from '../execution/checkpoint';
import { politicsCapacity } from '../execution/resources';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { runPoliticsSimulation } from '../simulation-scrutiny';
import { prepareVoteEffectCompute, createVoteEffectComputePacket, type VoteEffectComputePacket } from './compute';
import { prepareVoteEffectSource } from './preparation';
import { VoteEffectExecution, type VoteEffectComputeWorker, type VoteEffectProgress } from './execution';
import { MemoryVoteEffectStore } from './store';
import { sealSession, verifySession } from './session';
import { VoteEffectAccumulator, projectVoteEffectSeats, voteEffectDifferences } from './aggregation';
import { perturbVoteEffectInput } from './perturbation';

const analysisImplementation = 'vote-effect-test-build';
async function setup(law: typeof REFORM | typeof ROSATELLUM = REFORM, model: 'M01' | 'M02' = 'M01', n = 2, workers = 1,
  store = new MemoryVoteEffectStore()) {
  const f = await commonPoliticsFixture(law, model);
  f.scenario.execution.simulations = n; f.scenario.execution.workers = { kind: 'fixed', count: workers };
  const cache = new PoliticsPreparationCache(); let prepared: PreparedPoliticsExecution;
  const runtime = {
    async prepare(scenario: typeof f.scenario, _force = false, checkpoint?: Parameters<typeof checkpointStates>[0]) {
      const restored = checkpoint ? await checkpointStates(checkpoint, scenario, f.readers.implementationId) : undefined;
      prepared = await preparePoliticsExecution(scenario, f.readers, { cache, numericStates: restored?.states });
      return { keys: prepared.keys, reuse: prepared.reuse, capacity: politicsCapacity(await createPoliticsComputePacket(prepared), { hardwareConcurrency: 8 }) };
    },
    async executionContext() { return { packet: await createPoliticsComputePacket(prepared), context: prepared.analysisContext, checkpoint: await executionCheckpoint(prepared) }; },
  };
  const packets: VoteEffectComputePacket[] = [], dispatched: string[] = [];
  const factory = (): VoteEffectComputeWorker => {
    let compute: Awaited<ReturnType<typeof prepareVoteEffectCompute>>;
    return { async initialize(packet) { packets.push(packet); compute = await prepareVoteEffectCompute(packet, analysisImplementation, f.readers.implementationId); },
      async plan(id) { dispatched.push(`plan:${id}`); return compute.plan(id); },
      async analyze(id, h, unavailable) { dispatched.push(`analyze:${id}`); return compute.analyze(id, h, unavailable); }, close() {} };
  };
  const engine = (createWorker = factory) => new VoteEffectExecution(store, (s, source, strict) => prepareVoteEffectSource(runtime, s, source, strict), createWorker,
    { hardwareConcurrency: 8, deviceMemory: 32 }, analysisImplementation);
  const e = engine();
  const view = await e.prepare(f.scenario, n);
  const destinations = ['camera', 'senato'].map(ch => view.catalogue.destinations.find(d => d.location.chamber === ch &&
    (law === REFORM ? d.location.code === 'camera-lazio-01' || d.location.code === 'senato-lazio-01' : true)) ?? view.catalogue.destinations.find(d => d.location.chamber === ch)!);
  const options = { id: 'analysis', owner: 'browser', destinations: destinations.map(d => d.location), increment: { kind: 'manual' as const, votes: 1 } };
  return { f, e, engine, view, options, packets, dispatched, store, runtime, cache, factory };
}

describe('standalone vote-effect execution and durable prefixes', () => {
  it.each([[ROSATELLUM, 'M01'], [ROSATELLUM, 'M02'], [REFORM, 'M01'], [REFORM, 'M02']] as const)(
    '%s/%s starts without results and matches ordinary base/paired scrutiny', async (law, model) => {
      const f = await setup(law, model, 1);
      const progress: VoteEffectProgress[] = [];
      const result = await f.e.start(f.options, p => progress.push(p));
      expect(result.phase).toBe('complete'); expect(result.statistics?.requested).toBe(1);
      expect(progress.at(-1)?.measurements?.workers).toEqual({ planning: 1, analysis: 1 });
      expect(progress.at(-1)?.measurements?.commits).toBe(4);
      expect(progress.at(-1)?.measurements?.wallMs.storage).toBeGreaterThanOrEqual(0);
      const packet = f.packets[0], ordinary = await preparePoliticsExecution(packet.politics.scenario, f.f.readers, { cache: f.cache });
      const generated = ordinary.generate(1), base = runPoliticsSimulation(generated.request);
      const computed = await prepareVoteEffectCompute(packet, analysisImplementation, f.f.readers.implementationId);
      let first = true;
      const batch = await computed.analyze(1, 1, false, undefined, (request, ...rest) => {
        if (first) { expect(request).toEqual(generated.request); first = false; }
        return runPoliticsSimulation(request, ...rest);
      });
      expect(batch.work?.votesMs).toBeGreaterThanOrEqual(0);
      expect(batch.work?.assemblyMs).toBeGreaterThanOrEqual(0);
      expect(batch.work?.alternatives.map(a => a.listId)).toEqual(batch.delta.alternatives.map(a => a.listId));
      const projected = projectVoteEffectSeats(packet.request, packet.layout, 1, generated.request, base);
      for (const alternative of batch.delta.alternatives) {
        const input = perturbVoteEffectInput(packet.request, generated.request, alternative.listId, 1, generated.votes.counts);
        expect(alternative.differences).toEqual(voteEffectDifferences(packet.layout, projected,
          projectVoteEffectSeats(packet.request, packet.layout, 1, input, runPoliticsSimulation(input))));
      }
      const stats = new VoteEffectAccumulator(packet.request, packet.layout, 1); stats.observe(batch.delta);
      expect(result.statistics).toEqual(stats.statistics());
      await verifySession(await f.store.read('analysis', 'browser'));
    }, 60_000);

  it('resumes planning and paired commits without duplication; keeps N in partial statistics', async () => {
    const f = await setup(REFORM, 'M02', 3);
    const first = await f.e.start(f.options, p => { if (p.phase === 'planning' && p.completed === 1) f.e.cancel(); });
    expect(first.planning.completed).toBe(1);
    // Neither the mutable draft nor any ordinary result participates in resume.
    f.f.scenario.name = 'Edited draft';
    f.dispatched.length = 0;
    const secondEngine = f.engine();
    const second = await secondEngine.resume('analysis', 'browser', p => {
      if (p.phase === 'analysis' && p.completed === 1) secondEngine.cancel();
    });
    expect(f.dispatched).not.toContain('plan:1');
    expect(second.statistics).toMatchObject({ requested: 3, processed: 1 });
    f.dispatched.length = 0;
    const complete = await f.engine().resume('analysis', 'browser');
    expect(complete.statistics).toMatchObject({ requested: 3, processed: 3 });
    expect(f.dispatched).toEqual(['analyze:2', 'analyze:3']);
    await verifySession(await f.store.read('analysis', 'browser'));
    const saved = await f.store.read('analysis', 'browser');
    saved.session.planning = { ...saved.session.planning, available: saved.session.planning.available - 1 };
    await expect(verifySession(saved)).rejects.toThrow('damaged');
    await f.store.delete('analysis', 'browser'); await expect(f.store.read('analysis', 'browser')).rejects.toThrow('does not exist');
  }, 60_000);

  it('one and multiple workers give the same aggregate and h', async () => {
    const f = await setup(REFORM, 'M01', 2, 1), one = await f.e.start(f.options);
    const g = await setup(REFORM, 'M01', 2, 2), many = await g.e.start(g.options);
    // Worker count belongs to the scenario key, not to the statistical measures.
    expect(many.statistics?.alternatives).toEqual(one.statistics?.alternatives);
    expect(many.plan).toEqual(one.plan);
    expect(g.packets.length).toBe(4);
  }, 60_000);

  it('reuses fitting for a new N, rejects an incompatible optional checkpoint without rebinding it', async () => {
    const f = await setup(REFORM, 'M02', 1);
    const source = await f.runtime.executionContext();
    const target = { ...f.f.scenario, execution: { ...f.f.scenario.execution, simulations: 2 } };
    const next = await prepareVoteEffectSource(f.runtime, target, { scenario: source.packet.scenario, checkpoint: source.checkpoint });
    expect(next.preparation.reuse.fit).toBe(true); expect(next.preparation.reuse.profiles).toBe(true);
    expect(next.packet.scenario.execution.simulations).toBe(2);
    const bad = { scenario: target, checkpoint: source.checkpoint };
    const ordinary = await prepareVoteEffectSource(f.runtime, target, bad);
    expect(ordinary.note).toContain('facoltativo');
    await expect(prepareVoteEffectSource(f.runtime, target, bad, true)).rejects.toThrow();
    f.cache.clear(); // The preview's owned checkpoint, rather than a live fit cache, must enable reuse.
    const view = await f.e.prepare(target, 2); expect(view.snapshot.scenarioSha256).not.toEqual(f.view.snapshot.scenarioSha256);
    expect(view.preparation.reuse).toEqual({ fit: true, profiles: true });
  }, 60_000);

  it('retains failed base/alternative diagnostics and does not retry unavailable generation', async () => {
    const f = await setup(REFORM, 'M01', 1); await f.e.start(f.options);
    const packet = f.packets[0], compute = await prepareVoteEffectCompute(packet, analysisImplementation, f.f.readers.implementationId);
    let calls = 0;
    const failed = await compute.analyze(1, 1, false, undefined, () => { calls++; throw new TypeError('injected legal error', { cause: new Error('root') }); });
    expect(calls).toBe(1 + failed.delta.alternatives.length);
    expect(failed.diagnostics.find(d => d.stage === 'base')).toMatchObject({ stage: 'base', error: { name: 'TypeError', message: 'injected legal error', cause: { message: 'root' } } });
    expect(failed.diagnostics.some(d => d.stage === 'alternative' && d.listId)).toBe(true);
    expect(failed.delta.alternatives[0].differences).toEqual(packet.layout.cells.map(c => ({ lower: -c.capacity, upper: c.capacity })));
    calls = 0; await compute.analyze(1, 1, true, undefined, () => { calls++; throw new Error('never'); }); expect(calls).toBe(0);
  }, 60_000);

  it('rejects concurrent stale commits and damaged owned checkpoints', async () => {
    const f = await setup(); await f.e.start(f.options, () => f.e.cancel());
    const saved = await f.store.read('analysis', 'browser'), { sha256: _old, ...body } = saved.session;
    const next = await sealSession({ ...body, revision: body.revision + 1 });
    await f.store.commit(body.revision, next);
    await expect(f.store.commit(body.revision, next)).rejects.toThrow('another execution');
    const damaged = { ...saved, checkpoint: { ...saved.checkpoint, scenario: { ...saved.checkpoint.scenario, name: 'corrupted' } } };
    await expect(verifySession(damaged)).rejects.toThrow('damaged');
  }, 60_000);

  it('keeps the previous durable prefix after a storage failure and explicitly copies it to temporary storage', async () => {
    const f = await setup(REFORM, 'M01', 2), commit = f.store.commit.bind(f.store);
    f.store.commit = async (revision, session, evidence) => {
      if (evidence?.phase === 'analysis' && evidence.simulation === 2) throw new DOMException('injected quota', 'QuotaExceededError');
      return commit(revision, session, evidence);
    };
    await expect(f.e.start(f.options)).rejects.toThrow('quota');
    const saved = await f.store.read('analysis', 'browser');
    expect(saved.session.aggregate?.completed).toBe(1); await verifySession(saved);
    const temporary = new MemoryVoteEffectStore(); await temporary.import(saved);
    expect((await temporary.read('analysis', 'browser')).session).toEqual(saved.session);
    expect(temporary.persistence).toBe('temporary');
    f.store.commit = commit; f.dispatched.length = 0;
    const complete = await f.engine().resume('analysis', 'browser');
    expect(complete.statistics?.processed).toBe(2); expect(f.dispatched).toEqual(['analyze:2']);
  }, 60_000);

  it('retains failed planning membership through resume instead of redrawing the failed ID', async () => {
    const f = await setup(REFORM, 'M01', 2);
    const e = f.engine(() => {
      const worker = f.factory(), plan = worker.plan.bind(worker);
      worker.plan = async id => id === 1 ? { simulation: id, observation: { kind: 'unavailable', simulation: id },
        diagnostics: [{ stage: 'generation', error: { code: 'INJECTED_GENERATION', message: 'No substitute draw' } }],
        timings: { generationMs: 1, baseMs: 0, alternativesMs: 0, projectionMs: 0 } } : plan(id);
      return worker;
    });
    await e.prepare(f.f.scenario, 2);
    const partial = await e.start(f.options, p => { if (p.phase === 'analysis' && p.completed === 0) e.cancel(); });
    expect(partial.plan?.coverage).toEqual({ requested: 2, available: 1, unavailable: 1 });
    const saved = await f.store.read('analysis', 'browser'); expect(await verifySession(saved)).toEqual([1]);
    f.dispatched.length = 0;
    const complete = await f.engine().resume('analysis', 'browser');
    expect(complete.statistics).toMatchObject({ requested: 2, processed: 2 });
    expect(complete.statistics!.alternatives[0].measures.some(m => m.positive.unknown >= 1)).toBe(true);
    const restored = await f.store.read('analysis', 'browser');
    const rows = [];
    for await (const row of restored.evidence) rows.push(row);
    expect(rows.find(r => r.phase === 'planning' && r.simulation === 1)?.diagnostics[0].error?.code).toBe('INJECTED_GENERATION');
    expect(await f.store.evidence('analysis', 'browser', 'planning', 0, 1)).toMatchObject({
      committedThrough: 2, nextAfter: 1, rows: [{ simulation: 1, unavailable: true }] });
    expect(await f.store.evidence('analysis', 'browser', 'planning', 1, 1)).toMatchObject({ nextAfter: null, rows: [{ simulation: 2 }] });
    await expect(f.store.evidence('analysis', 'browser', 'analysis', 0, 129)).rejects.toThrow('128');
  }, 60_000);
});
