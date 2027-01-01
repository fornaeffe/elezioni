import type { WorkerRpcReply } from '../../core/worker-rpc';
import type { PoliticsScenario } from '../scenario/schema';
import type { VoteEffectExecution, VoteEffectProgress, VoteEffectStart } from './execution';
import type { VoteEffectCheckpoint } from './session';

export type VoteEffectTaskRequest = { type: 'vote-effect-task'; requestId: number } & (
  { action: 'inspect'; basePath: string; scenario: PoliticsScenario } |
  { action: 'prepare'; basePath: string; scenario: PoliticsScenario; simulations?: number; source?: VoteEffectCheckpoint; centralPreview?: boolean } |
  { action: 'start'; options: VoteEffectStart } | { action: 'resume' | 'load' | 'delete'; id: string; owner: string; basePath: string } |
  { action: 'list' | 'index'; owner: string } | { action: 'storage'; persistence: 'persistent' | 'temporary'; copy?: { id: string; owner: string } } |
  { action: 'evidence'; id: string; owner: string; phase: 'planning' | 'analysis'; after: number; limit: number } |
  { action: 'cancel' | 'dispose' });
export type VoteEffectTaskReply = WorkerRpcReply<VoteEffectProgress>;
export type VoteEffectPreparationView = Awaited<ReturnType<VoteEffectExecution['prepare']>>;
