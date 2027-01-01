import { runOrderedPool } from '../../core/ordered-pool';
import { structuredHash } from '../../core/structured-hash';
import type { WorkerResourceHints } from '../../core/reform-worker-capacity';
import { politicsCapacity, politicsRunResources, politicsScratchBytes } from '../execution/resources';
import { retainedBytes } from '../reform-2026/vote-share/fit-resources';
import type { SeatTableBundle } from '../reform-2026/endowments';
import type { RosatellumSeats } from '../execution/rosatellum';
import { REFORM, type PoliticsScenario } from '../scenario/schema';
import { activeGenerator } from '../scenario/registry';
import { canonicalJson } from '../scenario/dependencies';
import { politicsCentralBallots } from '../execution/central-ballots';
import { buildVoteEffectCatalogue } from './geography';
import { createVoteEffectRequest, createVoteEffectSnapshot } from './snapshot';
import { VoteEffectAccumulator, createVoteEffectResultLayout } from './aggregation';
import { VoteEffectPlanner } from './planning';
import { createVoteEffectComputePacket, voteEffectReplayFingerprint, type VoteEffectComputePacket, type VoteEffectAnalysisBatch, type VoteEffectPlanningBatch } from './compute';
import { sealEvidence, sealSession, verifySession, voteEffectSessionView, type VoteEffectCheckpoint, type VoteEffectSession } from './session';
import { voteEffectScenario, type VoteEffectPreparation, type VoteEffectPreparer } from './preparation';
import type { VoteEffectStore } from './store';
import { voteEffectError } from './contract';
import { voteEffectImplementation } from './build';
import type { VoteEffectCatalogue } from './types';
import { voteEffectMeasurements, type VoteEffectMeasurements } from './measurements';

export interface VoteEffectProgress {
  phase: 'preparation' | 'planning' | 'analysis'; completed: number; total: number;
  persistence: VoteEffectStore['persistence']; elapsedMs: number;
  measurements?: VoteEffectMeasurements;
}
export interface VoteEffectComputeWorker {
  initialize(packet: VoteEffectComputePacket): Promise<void>;
  plan(simulation: number): Promise<VoteEffectPlanningBatch>;
  analyze(simulation: number, increment: number, unavailable: boolean): Promise<VoteEffectAnalysisBatch>;
  cancel?(): void;
  close(): void;
}
export type VoteEffectStart = Parameters<typeof createVoteEffectRequest>[2];
export class VoteEffectExecution {
  private prepared?: { value: VoteEffectPreparation; catalogue: VoteEffectCatalogue };
  private cancelled = false;
  private busy = false;
  private readonly workers = new Set<VoteEffectComputeWorker>();
  constructor(private readonly store: VoteEffectStore, private readonly preparer: VoteEffectPreparer,
    private readonly createWorker: () => VoteEffectComputeWorker, private readonly hints: WorkerResourceHints,
    private readonly implementationId = voteEffectImplementation) {}
  cancel() { this.cancelled = true; for (const w of this.workers) w.cancel?.(); }
  private checkCancelled() { if (this.cancelled) throw new DOMException('Analysis cancelled', 'AbortError'); }
  private async exclusive<T>(action: () => Promise<T>) {
    if (this.busy) voteEffectError('BUSY', 'Analysis execution is already active');
    this.busy = true; this.cancelled = false;
    try { return await action(); } finally { this.busy = false; }
  }
  private async prepareValue(scenario: PoliticsScenario, source?: VoteEffectCheckpoint, strict = false) {
    const value = await this.preparer(scenario, source, strict); this.checkCancelled();
    if (canonicalJson(value.packet.scenario) !== canonicalJson(scenario)) voteEffectError('STALE_PREPARATION', 'Prepared scenario differs from the requested analysis');
    const seats = value.context.seats;
    const catalogue = buildVoteEffectCatalogue(scenario, value.context.geography, scenario.selection.scrutiny.id === REFORM
      ? { law: REFORM, seats: seats as SeatTableBundle } : { law: scenario.selection.scrutiny.id, seats: seats as RosatellumSeats });
    return { value, catalogue };
  }
  prepare(value: unknown, simulations?: number, source?: VoteEffectCheckpoint, centralPreview = false) {
    return this.exclusive(async () => {
      const previous = this.prepared?.value;
      this.prepared = undefined;
      // Re-enter through the original checkpoint's full scenario, then let the
      // shared stage cache establish compatibility with the new target/N.
      const reusable = source ?? (previous?.checkpoint ? { scenario: previous.packet.scenario, checkpoint: previous.checkpoint } : undefined);
      const prepared = await this.prepareValue(voteEffectScenario(value, simulations), reusable);
      this.prepared = prepared;
      return { snapshot: await createVoteEffectSnapshot(prepared.value.packet.scenario, prepared.value.context.domain,
        prepared.value.packet.scenario.execution.simulations), catalogue: prepared.catalogue,
        centralBallots: centralPreview ? politicsCentralBallots(prepared.value.packet.inputs) : undefined,
        preparation: prepared.value.preparation, note: prepared.value.note, persistence: this.store.persistence,
        capacity: this.capacity(prepared.value.packet) };
    });
  }
  private capacity(packet: VoteEffectPreparation['packet'], aggregateBytes = 0) {
    return politicsCapacity(packet, this.hints, aggregateBytes, politicsScratchBytes(packet.scenario));
  }
  start(options: VoteEffectStart, progress: (p: VoteEffectProgress) => void = () => undefined) {
    return this.exclusive(async () => {
      if (!this.prepared || !this.implementationId) voteEffectError('NOT_PREPARED', 'Prepare a valid scenario before starting the analysis');
      const { value, catalogue } = this.prepared, scenario = value.packet.scenario;
      const snapshot = await createVoteEffectSnapshot(scenario, value.context.domain, scenario.execution.simulations);
      const request = await createVoteEffectRequest(snapshot, catalogue, options);
      const seats = value.context.seats;
      const endowments = Object.fromEntries(seats.chambers.filter(c => scenario.renewal === 'joint' || scenario.renewal === c.chamber)
        .map(c => [c.chamber, 'totalSeats' in c ? c.totalSeats : c.colleges.reduce((n, p) => n + p.seatsWithoutBonus, 0)]));
      const layout = createVoteEffectResultLayout(request, endowments);
      const packet = await createVoteEffectComputePacket(value.packet, request, layout, this.implementationId);
      const checkpoint: VoteEffectCheckpoint = { scenario, checkpoint: value.checkpoint };
      const session = await sealSession({ version: 1, id: request.id, owner: request.owner, revision: 0,
        updatedAt: new Date().toISOString(), request, layout, catalogue, phase: 'planning', planning: new VoteEffectPlanner(request).checkpoint(),
        binding: { implementationId: this.implementationId, politicsImplementation: value.packet.implementationId,
          packetSha256: await voteEffectReplayFingerprint(value.packet), checkpointSha256: await structuredHash(checkpoint), ...value.packet.keys }, evidenceHash: '' });
      this.checkCancelled(); await this.store.create(session, checkpoint);
      // The session owns its checkpoint now. Release the preparation context
      // before allocating the compute pool; only the compact packet is needed.
      this.prepared = undefined;
      return this.run(session, packet, [], progress);
    });
  }
  resume(id: string, owner: string, progress: (p: VoteEffectProgress) => void = () => undefined) {
    return this.exclusive(async () => {
      const saved = await this.store.read(id, owner), s = saved.session;
      const unavailable = await verifySession(saved); this.checkCancelled();
      if (!this.implementationId || s.binding.implementationId !== this.implementationId)
        voteEffectError('IMPLEMENTATION_MISMATCH', 'Analysis was created by a different implementation');
      if (s.phase === 'complete' || s.phase === 'blocked') return voteEffectSessionView(s);
      if (activeGenerator(s.request.snapshot.scenario).id === 'M02' && !saved.checkpoint.checkpoint)
        voteEffectError('INVALID_CHECKPOINT', 'M02 analysis has no owned numeric checkpoint');
      const prepared = await this.prepareValue(s.request.snapshot.scenario, saved.checkpoint, true);
      if (await voteEffectReplayFingerprint(prepared.value.packet) !== s.binding.packetSha256 || prepared.value.packet.implementationId !== s.binding.politicsImplementation)
        voteEffectError('PROVENANCE_MISMATCH', 'Regenerated compute inputs differ from the committed analysis');
      const request = await createVoteEffectRequest(await createVoteEffectSnapshot(prepared.value.packet.scenario,
        prepared.value.context.domain, s.planning.requested), prepared.catalogue,
      { id, owner, destinations: s.request.selection.destinations.map(d => d.location), mode: s.request.selection.mode, increment: s.request.increment });
      if (canonicalJson(request) !== canonicalJson(s.request) || canonicalJson(prepared.catalogue) !== canonicalJson(s.catalogue))
        voteEffectError('PROVENANCE_MISMATCH', 'Analysis request or geography differs from the committed snapshot');
      const packet = await createVoteEffectComputePacket(prepared.value.packet, request, s.layout, this.implementationId);
      return this.run(s, packet, unavailable, progress);
    });
  }
  private async run(initial: VoteEffectSession, packet: VoteEffectComputePacket, unavailableIds: readonly number[],
    progress: (p: VoteEffectProgress) => void) {
    let s = initial; const unavailable = new Set(unavailableIds), started = performance.now(), total = s.planning.requested;
    const measurements = voteEffectMeasurements();
    let runningPhase: { phase: 'planning' | 'analysis'; started: number } | undefined;
    const planner = new VoteEffectPlanner(s.request, s.planning, unavailableIds);
    const publish = () => progress({ phase: s.phase === 'planning' ? 'planning' : 'analysis', total,
      completed: s.phase === 'planning' ? s.planning.completed : s.aggregate?.completed ?? 0,
      persistence: this.store.persistence, elapsedMs: performance.now() - started,
      measurements: { ...measurements, workers: { ...measurements.workers }, wallMs: { ...measurements.wallMs,
        ...(runningPhase ? { [runningPhase.phase]: measurements.wallMs[runningPhase.phase] + performance.now() - runningPhase.started } : {}) } } });
    const commit = async (update: Partial<VoteEffectSession>, evidence?: VoteEffectPlanningBatch | VoteEffectAnalysisBatch) => {
      const sealingStarted = performance.now();
      const e = evidence ? await sealEvidence({ simulation: evidence.simulation, diagnostics: evidence.diagnostics, timings: evidence.timings,
        ...(evidence.work ? { work: evidence.work } : {}),
        phase: 'observation' in evidence ? 'planning' : 'analysis',
        ...('observation' in evidence ? { unavailable: evidence.observation.kind === 'unavailable' } : {}), previousHash: s.evidenceHash }) : undefined;
      const { sha256: _old, ...content } = s;
      const next = await sealSession({ ...content, ...update, evidenceHash: e?.sha256 ?? s.evidenceHash,
        revision: s.revision + 1, updatedAt: new Date().toISOString() });
      measurements.wallMs.sealing += performance.now() - sealingStarted;
      const storageStarted = performance.now();
      try { await this.store.commit(s.revision, next, e); }
      finally { measurements.wallMs.storage += performance.now() - storageStarted; }
      measurements.commits++; s = next; publish();
    };
    const pool = async <R extends { simulation: number }>(completed: number,
      compute: (worker: VoteEffectComputeWorker, simulation: number) => Promise<R>, consume: (result: R) => Promise<void>) => {
      const resources = politicsRunResources(packet.politics.scenario, this.capacity(packet.politics, retainedBytes(s.aggregate)));
      const phase = s.phase === 'planning' ? 'planning' : 'analysis';
      runningPhase = { phase, started: performance.now() };
      const workers: VoteEffectComputeWorker[] = [];
      try {
        for (let i = 0; i < Math.min(resources.actual, total - completed); i++) {
          this.checkCancelled(); const w = this.createWorker(); workers.push(w); this.workers.add(w);
          const initializationStarted = performance.now();
          try { await w.initialize(packet); }
          finally { measurements.wallMs.initialization += performance.now() - initializationStarted; }
          measurements.workers[phase] = workers.length;
        }
        await runOrderedPool(workers, total, () => this.cancelled, compute, async (_id, _w, result) => {
          // A result received after cancellation is discarded; only an atomic durable prefix is visible.
          this.checkCancelled(); await consume(result);
        }, completed);
      } finally {
        measurements.wallMs[phase] += performance.now() - runningPhase.started; runningPhase = undefined;
        for (const w of workers) { w.close(); this.workers.delete(w); }
      }
    };
    publish();
    try {
      if (s.phase === 'planning') {
        await pool(s.planning.completed, (w, id) => w.plan(id), async result => {
          const aggregationStarted = performance.now();
          planner.observe(result.observation);
          if (result.observation.kind === 'unavailable') unavailable.add(result.simulation);
          const planning = planner.checkpoint(); measurements.wallMs.aggregation += performance.now() - aggregationStarted;
          await commit({ planning }, result);
        });
        this.checkCancelled(); const plan = planner.finish();
        await commit({ plan, phase: plan.status === 'ready' ? 'analysis' : 'blocked', aggregate: plan.status === 'ready'
          ? new VoteEffectAccumulator(s.request, s.layout, plan.increment).checkpoint() : undefined });
      }
      if (s.phase === 'analysis' && s.plan?.status === 'ready') {
        const increment = s.plan.increment, accumulator = new VoteEffectAccumulator(s.request, s.layout, increment, s.aggregate);
        await pool(s.aggregate?.completed ?? 0, (w, id) => w.analyze(id, increment, unavailable.has(id)), async result => {
          const aggregationStarted = performance.now();
          accumulator.observe(result.delta); const aggregate = accumulator.checkpoint();
          measurements.wallMs.aggregation += performance.now() - aggregationStarted;
          await commit({ aggregate }, result);
        });
        this.checkCancelled(); await commit({ phase: 'complete' });
      }
    } catch (error) {
      if (!(this.cancelled && error instanceof Error && error.name === 'AbortError')) throw error;
    }
    return voteEffectSessionView(s);
  }
}
