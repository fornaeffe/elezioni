import type { VoteEffectProgress } from '../../src/lib/politics/vote-effect/execution';
import type { VoteEffectPreparationView } from '../../src/lib/politics/vote-effect/protocol';
import type { VoteEffectSessionView } from '../../src/lib/politics/vote-effect/session';
import type { ErrorDiagnostic } from '../../src/lib/core/operation-error';
export interface VoteEffectCampaignProbe {
  progress: VoteEffectProgress | null; preparation: Pick<VoteEffectPreparationView, 'preparation' | 'capacity' | 'persistence'> | null;
  result: VoteEffectSessionView | null; error: ErrorDiagnostic | null; id: string | null; owner: string | null;
  phase: string; preparationMs: number | null; executionMs: number | null;
  errorAction: string | null;
  request(action: string, fields?: object): Promise<unknown>;
}
declare global { interface Window { __voteEffectCampaign: VoteEffectCampaignProbe } }
/** Observe the same RPC as the real page, without cloning vote/fitting arrays or
 * replacing its controller. Private negative IDs are only used after it is idle. */
export function installVoteEffectCampaignProbe() {
  let worker: Worker | undefined, sequence = 0;
  const observed = new WeakSet<Worker>(), pending = new Map<number, { action: string; started: number }>();
  const calls = new Map<number, { resolve(value: unknown): void; reject(error: unknown): void }>();
  const probe: VoteEffectCampaignProbe = { progress: null, preparation: null, result: null, error: null, id: null, owner: null,
    phase: 'page', preparationMs: null, executionMs: null, errorAction: null,
    request(action, fields = {}) {
      if (!worker) return Promise.reject(new Error('Analysis coordinator is not available'));
      const requestId = --sequence;
      return new Promise((resolve, reject) => {
        calls.set(requestId, { resolve, reject });
        worker!.postMessage({ type: 'vote-effect-task', requestId, action, basePath: '/elezioni', ...fields });
      });
    } };
  window.__voteEffectCampaign = probe;
  const post = Worker.prototype.postMessage;
  Worker.prototype.postMessage = function(message: unknown, options?: Transferable[] | StructuredSerializeOptions) {
    const m = message as { type?: string; requestId: number; action: string; options?: { id: string; owner: string } };
    if (m?.type === 'vote-effect-task') {
      worker = this;
      if (!observed.has(this)) {
        observed.add(this);
        const failed = (event: Event) => {
          probe.error = { code: 'CAMPAIGN_WORKER_ERROR', message: event instanceof ErrorEvent ? event.message : event.type };
          probe.phase = 'failed';
          for (const call of calls.values()) call.reject(probe.error); calls.clear();
        };
        this.addEventListener('error', failed); this.addEventListener('messageerror', failed);
        this.addEventListener('message', ({ data: r }) => {
          if (r?.type !== 'vote-effect-task') return;
          if (calls.has(r.requestId) && !('progress' in r)) {
            const call = calls.get(r.requestId)!; calls.delete(r.requestId);
            if (r.ok) call.resolve(r.data); else call.reject(r.error);
          }
          const task = pending.get(r.requestId); if (!task) return;
          if ('progress' in r) { probe.progress = r.progress; probe.phase = r.progress.phase; return; }
          pending.delete(r.requestId);
          if (!r.ok && r.requestId >= 0) { probe.error = r.error; probe.errorAction = task.action; probe.phase = 'failed'; return; }
          if (task.action === 'index' && probe.phase === 'initialization') probe.phase = 'page-ready';
          if (task.action === 'inspect') probe.phase = 'scenario-ready';
          if (task.action === 'prepare') {
            probe.preparation = { preparation: r.data.preparation, capacity: r.data.capacity, persistence: r.data.persistence };
            probe.preparationMs = performance.now() - task.started;
          }
          if (task.action === 'start') { probe.result = r.data; probe.executionMs = performance.now() - task.started; probe.phase = r.data.phase; }
        });
      }
      pending.set(m.requestId, { action: m.action, started: performance.now() });
      if (m.action === 'index' && probe.phase === 'page') probe.phase = 'initialization';
      if (m.action === 'inspect') probe.phase = 'inspection';
      if (m.action === 'prepare') probe.phase = 'preparation';
      if (m.action === 'start') { probe.id = m.options!.id; probe.owner = m.options!.owner; probe.phase = 'session-setup'; probe.progress = null; }
    }
    return post.call(this, message, Array.isArray(options) ? { transfer: options } : options ?? {});
  };
}
