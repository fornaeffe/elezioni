import { structuredHash } from '../../core/structured-hash';
import { errorDiagnostic, type ErrorDiagnostic } from '../../core/operation-error';
import type { ScrutinyWarning } from '../../core/diagnostics';
import { canonicalJson } from '../scenario/dependencies';
import { preparePoliticsCompute, type PoliticsComputePacket } from '../execution/compute-packet';
import { runPoliticsSimulation, type PoliticsSimulationRequest, type PoliticsSimulationResult } from '../simulation-scrutiny';
import { voteEffectImplementation } from './build';
import { voteEffectError } from './contract';
import { projectVoteEffectSeats, voteEffectDifferences } from './aggregation';
import { perturbVoteEffectInput, voteEffectBallotCounts } from './perturbation';
import { VoteEffectPlanner } from './planning';
import type { VoteEffectDeltaBatch, VoteEffectPlanningObservation, VoteEffectRequest, VoteEffectResultLayout } from './types';

export interface VoteEffectComputePacket {
  version: 1; implementationId: string; politics: PoliticsComputePacket;
  request: VoteEffectRequest; layout: VoteEffectResultLayout; sha256: string;
}
export interface VoteEffectDiagnostic {
  stage: 'generation' | 'planning' | 'base' | 'alternative'; listId?: string;
  error?: ErrorDiagnostic; warnings?: readonly ScrutinyWarning[];
}
export interface VoteEffectEvidence {
  simulation: number; diagnostics: VoteEffectDiagnostic[];
  timings: { generationMs: number; baseMs: number; alternativesMs: number; projectionMs: number };
  /** Small profiling evidence; old saved sessions may omit it. No vote arrays. */
  work?: { votesMs: number; assemblyMs: number; ballotCountsMs: number; baseScrutinyMs: number;
    alternatives: { listId: string; perturbationMs: number; scrutinyMs: number; scrutinyCalls: number }[] };
}
export interface VoteEffectPlanningBatch extends VoteEffectEvidence { observation: VoteEffectPlanningObservation }
export interface VoteEffectAnalysisBatch extends VoteEffectEvidence { delta: VoteEffectDeltaBatch }

/** Graph aliasing is transport-owned and may change after a verified cache or
 * portable-checkpoint restore. Replay binds every value, not object sharing. */
export function voteEffectReplayFingerprint(packet: PoliticsComputePacket) {
  const { sha256: _transport, ...values } = packet;
  return structuredHash(values, 'content');
}

export async function createVoteEffectComputePacket(politics: PoliticsComputePacket, request: VoteEffectRequest,
  layout: VoteEffectResultLayout, implementationId = voteEffectImplementation): Promise<VoteEffectComputePacket> {
  if (!implementationId) voteEffectError('IMPLEMENTATION_MISMATCH', 'Missing vote-effect build identity');
  const content = { version: 1 as const, implementationId, politics, request, layout };
  return { ...content, sha256: await structuredHash(content) };
}

export async function prepareVoteEffectCompute(packet: VoteEffectComputePacket,
  implementationId = voteEffectImplementation, politicsImplementation?: string) {
  const { sha256, ...content } = packet;
  if (packet.version !== 1 || !implementationId || implementationId !== packet.implementationId ||
    sha256 !== await structuredHash(content) || packet.layout.requestKey !== packet.request.key ||
    canonicalJson(packet.politics.scenario) !== canonicalJson(packet.request.snapshot.scenario))
    voteEffectError('IMPLEMENTATION_MISMATCH', 'Incompatible or damaged analysis compute packet');
  const prepared = await preparePoliticsCompute(packet.politics, politicsImplementation);
  const { request, layout } = packet;
  const planningValidator = new VoteEffectPlanner(request);
  const alternatives = request.selection.alternatives.filter(a => !a.issues.length);
  const empty = (simulation: number) => ({ simulation, layoutKey: layout.key,
    alternatives: alternatives.map(a => ({ listId: a.listId,
      differences: layout.cells.map(c => ({ lower: -c.capacity, upper: c.capacity })) })) });
  const evidence = (simulation: number): VoteEffectEvidence => ({ simulation, diagnostics: [],
    timings: { generationMs: 0, baseMs: 0, alternativesMs: 0, projectionMs: 0 },
    work: { votesMs: 0, assemblyMs: 0, ballotCountsMs: 0, baseScrutinyMs: 0, alternatives: [] } });
  const generate = (simulation: number, e: VoteEffectEvidence) => prepared.generate(simulation, (stage, ms) => {
    e.work![stage === 'votes' ? 'votesMs' : 'assemblyMs'] += ms;
  });
  const report = (e: VoteEffectEvidence, stage: VoteEffectDiagnostic['stage'], error: unknown, listId?: string) =>
    e.diagnostics.push({ stage, listId, error: errorDiagnostic(error, `VOTE_EFFECT_${stage.toUpperCase()}_FAILED`) });
  const warnings = (e: VoteEffectEvidence, stage: 'base' | 'alternative', result: PoliticsSimulationResult, listId?: string) => {
    const rows: ScrutinyWarning[] = result.algorithmId === 'politiche-r-parity-v1'
      ? [] // The legacy adapter has no warning channel; unresolved seats remain bounded in its ledger.
      : result.result.warnings.filter(w => w.severity !== 'info');
    if (rows.length) e.diagnostics.push({ stage, listId, warnings: rows });
  };
  return {
    async plan(simulation: number): Promise<VoteEffectPlanningBatch> {
      const e = evidence(simulation), started = performance.now();
      let observation: VoteEffectPlanningObservation;
      try {
        const generated = generate(simulation, e), countsStarted = performance.now();
        let ballots: ReturnType<typeof voteEffectBallotCounts>;
        try { ballots = voteEffectBallotCounts(request, generated.request, generated.votes.counts); }
        finally { e.work!.ballotCountsMs += performance.now() - countsStarted; }
        observation = { simulation, kind: 'available', ballots };
        // Validate physical counts before publishing an available planning ID.
        planningValidator.observe(observation);
      } catch (error) { report(e, 'planning', error); observation = { simulation, kind: 'unavailable' }; }
      e.timings.generationMs = performance.now() - started;
      return { ...e, observation };
    },
    async analyze(simulation: number, increment: number, unavailable = false,
      checkpoint: () => Promise<void> = async () => undefined,
      scrutinize: typeof runPoliticsSimulation = runPoliticsSimulation): Promise<VoteEffectAnalysisBatch> {
      const e = evidence(simulation);
      if (unavailable) return { ...e, delta: empty(simulation) };
      let generated: ReturnType<typeof prepared.generate>;
      let started = performance.now();
      try {
        generated = generate(simulation, e);
        const rows: ScrutinyWarning[] = generated.votes.trace.warnings.map(w => ({ ...w,
          severity: 'warning', electionKind: 'politiche', simulationId: simulation }));
        if (rows.length) e.diagnostics.push({ stage: 'generation', warnings: rows });
      }
      catch (error) { report(e, 'generation', error); return { ...e, delta: empty(simulation) }; }
      finally { e.timings.generationMs = performance.now() - started; }
      const project = (input?: PoliticsSimulationRequest, output?: PoliticsSimulationResult) => {
        const start = performance.now();
        try { return projectVoteEffectSeats(request, layout, simulation, input, output); }
        finally { e.timings.projectionMs += performance.now() - start; }
      };
      let base;
      started = performance.now();
      let priorProjection = e.timings.projectionMs;
      try {
        let result: ReturnType<typeof scrutinize>;
        const scrutinyStarted = performance.now();
        try { result = scrutinize(generated.request); }
        finally { e.work!.baseScrutinyMs += performance.now() - scrutinyStarted; }
        warnings(e, 'base', result); base = project(generated.request, result);
      }
      catch (error) { report(e, 'base', error); base = project(); }
      e.timings.baseMs = Math.max(0, performance.now() - started - (e.timings.projectionMs - priorProjection));
      const delta: VoteEffectDeltaBatch = { simulation, layoutKey: layout.key, alternatives: [] };
      const rows: VoteEffectDeltaBatch['alternatives'][number][] = [];
      for (const a of alternatives) {
        await checkpoint(); started = performance.now();
        priorProjection = e.timings.projectionMs;
        let counter;
        const work = { listId: a.listId, perturbationMs: 0, scrutinyMs: 0, scrutinyCalls: 0 };
        e.work!.alternatives.push(work);
        try {
          let input: ReturnType<typeof perturbVoteEffectInput>, result: ReturnType<typeof scrutinize>;
          let stageStarted = performance.now();
          try { input = perturbVoteEffectInput(request, generated.request, a.listId, increment, generated.votes.counts); }
          finally { work.perturbationMs += performance.now() - stageStarted; }
          stageStarted = performance.now(); work.scrutinyCalls++;
          try { result = scrutinize(input); }
          finally { work.scrutinyMs += performance.now() - stageStarted; }
          warnings(e, 'alternative', result, a.listId); counter = project(input, result);
        } catch (error) { report(e, 'alternative', error, a.listId); counter = project(); }
        e.timings.alternativesMs += Math.max(0, performance.now() - started - (e.timings.projectionMs - priorProjection));
        rows.push({ listId: a.listId, differences: voteEffectDifferences(layout, base, counter) });
      }
      await checkpoint();
      return { ...e, delta: { ...delta, alternatives: rows } };
    },
  };
}
