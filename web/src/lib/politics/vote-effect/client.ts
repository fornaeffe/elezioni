import { WorkerRpc } from '../../core/worker-rpc';
import type { PoliticsScenario } from '../scenario/schema';
import type { VoteEffectProgress, VoteEffectStart } from './execution';
import type { VoteEffectCheckpoint, VoteEffectSessionView, VoteEffectSessionSummary } from './session';
import type { VoteEffectInspection } from './inspection';
import type { VoteEffectPreparationView } from './protocol';
import type { VoteEffectEvidencePage } from './store';

export function createVoteEffectClient(basePath: string) {
  return new VoteEffectClient(new Worker(new URL('../../workers/vote-effect.worker.ts', import.meta.url), { type: 'module' }), basePath);
}

/** Owned by the analysis page; no fitting starts at construction. */
export class VoteEffectClient {
  private readonly rpc: WorkerRpc<VoteEffectProgress>;
  private active?: Promise<unknown>;
  private revision = 0;
  private closed?: Promise<void>;
  constructor(worker: Worker, private readonly basePath: string) { this.rpc = new WorkerRpc(worker, 'vote-effect-task'); }
  private track<T>(call: Promise<T>) {
    this.active = call;
    void call.finally(() => { if (this.active === call) this.active = undefined; }).catch(() => undefined);
    return call;
  }
  inspect(scenario: PoliticsScenario) {
    return this.track(this.rpc.call<VoteEffectInspection>('inspect', { basePath: this.basePath, scenario }));
  }
  prepare(scenario: PoliticsScenario, simulations?: number, source?: VoteEffectCheckpoint,
    progress?: (p: VoteEffectProgress) => void, centralPreview = false) {
    const revision = ++this.revision;
    return this.track(this.rpc.call<VoteEffectPreparationView>('prepare', { basePath: this.basePath, scenario, simulations, source, centralPreview },
      p => { if (revision === this.revision) progress?.(p); }));
  }
  start(options: VoteEffectStart, progress?: (p: VoteEffectProgress) => void) {
    const revision = ++this.revision;
    return this.track(this.rpc.call<VoteEffectSessionView>('start', { options }, p => { if (revision === this.revision) progress?.(p); }));
  }
  resume(id: string, owner: string, progress?: (p: VoteEffectProgress) => void) {
    const revision = ++this.revision;
    return this.track(this.rpc.call<VoteEffectSessionView>('resume', { basePath: this.basePath, id, owner }, p => { if (revision === this.revision) progress?.(p); }));
  }
  load(id: string, owner: string) { return this.rpc.call<VoteEffectSessionView>('load', { basePath: this.basePath, id, owner }); }
  list(owner: string) { return this.rpc.call<VoteEffectSessionView[]>('list', { owner }); }
  index(owner: string) { return this.rpc.call<VoteEffectSessionSummary[]>('index', { owner }); }
  evidence(id: string, owner: string, phase: 'planning' | 'analysis', after = 0, limit = 64) {
    return this.rpc.call<VoteEffectEvidencePage>('evidence', { id, owner, phase, after, limit });
  }
  delete(id: string, owner: string) { return this.rpc.call<void>('delete', { basePath: this.basePath, id, owner }); }
  /** Explicit choice after a quota failure; never an automatic persistence downgrade. */
  storage(persistence: 'persistent' | 'temporary', copy?: { id: string; owner: string }) {
    return this.rpc.call<void>('storage', { persistence, copy });
  }
  async cancel() { ++this.revision; const pending = this.active; await this.rpc.call<void>('cancel'); await pending?.catch(() => undefined); }
  close() {
    if (this.closed) return this.closed;
    ++this.revision;
    this.closed = new Promise<void>(resolve => {
      const stop = () => { this.rpc.close(); resolve(); };
      const timeout = setTimeout(stop, 2000);
      void this.rpc.call<void>('dispose').catch(() => undefined).finally(() => { clearTimeout(timeout); stop(); });
    });
    return this.closed;
  }
}
