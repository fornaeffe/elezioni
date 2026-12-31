import { structuredHash } from '../../core/structured-hash';
import type { PoliticsCheckpoint } from '../scenario/envelopes';
import type { VoteEffectPlannerState } from './planning';
import { VoteEffectPlanner } from './planning';
import { VoteEffectAccumulator, type VoteEffectAggregateState } from './aggregation';
import type { VoteEffectComputePacket, VoteEffectEvidence } from './compute';
import type { VoteEffectCatalogue, VoteEffectIncrementPlan } from './types';
import { voteEffectError } from './contract';

export interface VoteEffectBinding {
  implementationId: string; politicsImplementation: string; packetSha256: string;
  checkpointSha256: string; preparationKey: string; generationKey: string; assemblyKey: string;
}
export interface VoteEffectSession {
  version: 1; id: string; owner: string; revision: number; updatedAt: string;
  request: VoteEffectComputePacket['request']; layout: VoteEffectComputePacket['layout'];
  binding: VoteEffectBinding; catalogue: VoteEffectCatalogue;
  phase: 'planning' | 'analysis' | 'complete' | 'blocked';
  planning: VoteEffectPlannerState; plan?: VoteEffectIncrementPlan; aggregate?: VoteEffectAggregateState;
  evidenceHash: string; configurationSha256: string; sha256: string;
}
export type VoteEffectConfiguration = Pick<VoteEffectSession, 'request' | 'layout' | 'binding' | 'catalogue'>;
export type VoteEffectMutableState = Omit<VoteEffectSession, keyof VoteEffectConfiguration>;
export function splitVoteEffectSession(s: VoteEffectSession) {
  const { request, layout, binding, catalogue, ...state } = s;
  return { configuration: { request, layout, binding, catalogue }, state };
}
export interface VoteEffectCommitEvidence extends VoteEffectEvidence {
  phase: 'planning' | 'analysis'; unavailable?: boolean; previousHash: string; sha256: string;
}
export interface VoteEffectCheckpoint { scenario: VoteEffectSession['request']['snapshot']['scenario']; checkpoint: PoliticsCheckpoint | null }
export interface VoteEffectSaved { session: VoteEffectSession; checkpoint: VoteEffectCheckpoint;
  evidence: AsyncIterable<VoteEffectCommitEvidence> | Iterable<VoteEffectCommitEvidence> }
export async function sealSession(value: Omit<VoteEffectSession, 'sha256' | 'configurationSha256'> & { configurationSha256?: string }): Promise<VoteEffectSession> {
  const { request, layout, binding, catalogue, configurationSha256, ...state } = value;
  // Large immutable scenario/geography data are sealed once. ID commits hash
  // only bounded counters/columns and the configuration digest.
  const digest = configurationSha256 ?? await structuredHash({ request, layout, binding, catalogue });
  return { ...value, configurationSha256: digest, sha256: await structuredHash({ ...state, configurationSha256: digest }) };
}
export async function sealEvidence(value: Omit<VoteEffectCommitEvidence, 'sha256'>): Promise<VoteEffectCommitEvidence> {
  return { ...value, sha256: await structuredHash(value) };
}
export async function verifySession(saved: VoteEffectSaved): Promise<number[]> {
  const { session: s, checkpoint, evidence } = saved, { sha256, ...content } = s;
  if (s.version !== 1 || sha256 !== (await sealSession(content)).sha256 ||
    s.configurationSha256 !== await structuredHash(splitVoteEffectSession(s).configuration) || s.id !== s.request.id || s.owner !== s.request.owner ||
    s.binding.checkpointSha256 !== await structuredHash(checkpoint))
    voteEffectError('INVALID_CHECKPOINT', 'Analysis manifest or owned checkpoint is damaged');
  let chain = '', planning = 0, analysis = 0;
  const unavailable: number[] = [];
  for await (const e of evidence) {
    const { sha256: hash, ...body } = e;
    if (e.previousHash !== chain || hash !== await structuredHash(body) ||
      e.simulation !== (e.phase === 'planning' ? ++planning : ++analysis) ||
      (e.phase === 'planning' && analysis > 0) || (e.phase === 'analysis' && planning !== s.planning.requested))
      voteEffectError('INVALID_CHECKPOINT', 'Analysis evidence chain or simulation membership is damaged');
    if (e.phase === 'planning' && e.unavailable) unavailable.push(e.simulation);
    chain = hash;
  }
  if (chain !== s.evidenceHash || planning !== s.planning.completed || analysis !== (s.aggregate?.completed ?? 0))
    voteEffectError('INVALID_CHECKPOINT', 'Manifest and evidence prefixes disagree');
  const planner = new VoteEffectPlanner(s.request, s.planning, unavailable);
  if (s.phase !== 'planning') {
    const plan = planner.finish();
    if (await structuredHash(plan) !== await structuredHash(s.plan)) voteEffectError('INVALID_CHECKPOINT', 'Increment plan differs from committed planning');
    if (plan.status === 'ready') new VoteEffectAccumulator(s.request, s.layout, plan.increment, s.aggregate);
    if (s.phase === 'complete' && analysis !== s.planning.requested || s.phase === 'blocked' && plan.status !== 'blocked')
      voteEffectError('INVALID_CHECKPOINT', 'Invalid terminal analysis state');
  }
  return unavailable;
}
export function voteEffectSessionView(s: VoteEffectSession) {
  const statistics = s.plan?.status === 'ready'
    ? new VoteEffectAccumulator(s.request, s.layout, s.plan.increment, s.aggregate).statistics() : undefined;
  return { id: s.id, owner: s.owner, revision: s.revision, updatedAt: s.updatedAt, request: s.request,
    layout: s.layout, binding: s.binding, phase: s.phase, planning: s.planning, plan: s.plan, statistics };
}
export type VoteEffectSessionView = ReturnType<typeof voteEffectSessionView>;
export function voteEffectSessionSummary(s: VoteEffectSession) {
  const scenario = s.request.snapshot.scenario;
  return { id: s.id, updatedAt: s.updatedAt, name: scenario.name, law: scenario.selection.scrutiny.id,
    phase: s.phase, requested: s.planning.requested, planningCompleted: s.planning.completed, processed: s.aggregate?.completed ?? 0 };
}
export type VoteEffectSessionSummary = ReturnType<typeof voteEffectSessionSummary>;
