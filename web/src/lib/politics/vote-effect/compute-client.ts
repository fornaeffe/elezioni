import { WorkerRpc } from '../../core/worker-rpc';
import type { VoteEffectComputeWorker } from './execution';
import type { VoteEffectComputePacket, VoteEffectAnalysisBatch, VoteEffectPlanningBatch } from './compute';

export class VoteEffectComputeClient implements VoteEffectComputeWorker {
  private readonly rpc: WorkerRpc;
  constructor(worker: Worker) { this.rpc = new WorkerRpc(worker, 'vote-effect-compute'); }
  initialize(packet: VoteEffectComputePacket) { return this.rpc.call<void>('initialize', { packet }, undefined, 60_000); }
  plan(simulation: number) { return this.rpc.call<VoteEffectPlanningBatch>('plan', { simulation }); }
  analyze(simulation: number, increment: number, unavailable: boolean) {
    return this.rpc.call<VoteEffectAnalysisBatch>('analyze', { simulation, increment, unavailable });
  }
  cancel() { void this.rpc.call<void>('cancel').catch(() => undefined); }
  close() { this.rpc.close(); }
}
