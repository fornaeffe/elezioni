import { errorDiagnostic, OperationError, restoreOperationError, type ErrorDiagnostic } from './operation-error';

export type WorkerRpcReply<P> = { type: string; requestId: number } & (
  { ok: true; data: unknown } | { ok: false; error: ErrorDiagnostic } | { progress: P });
/** IDs are never reused; delayed replies/progress have no pending recipient. */
export class WorkerRpc<P = never> {
  private sequence = 0;
  private closed = false;
  private pending = new Map<number, { resolve(value: unknown): void; reject(error: Error): void; progress?: (p: P) => void; timer: ReturnType<typeof setTimeout> }>();
  constructor(readonly worker: Worker, private readonly type: string) {
    worker.addEventListener('message', this.receive); worker.addEventListener('error', this.failure); worker.addEventListener('messageerror', this.failure);
  }
  private receive = (event: MessageEvent<WorkerRpcReply<P>>) => {
    const m = event.data; if (m?.type !== this.type) return;
    const p = this.pending.get(m.requestId); if (!p) return;
    if ('progress' in m) { p.progress?.(m.progress); return; }
    clearTimeout(p.timer); this.pending.delete(m.requestId);
    if (m.ok) p.resolve(m.data); else p.reject(restoreOperationError(m.error));
  };
  private failure = (event: Event) => {
    const error = new OperationError('WORKER_EXECUTION_FAILED', 'Worker failed', {
      cause: event instanceof ErrorEvent ? event.error ?? event.message : undefined });
    this.rejectAll(error); this.close();
  };
  private rejectAll(error: Error) {
    for (const p of this.pending.values()) { clearTimeout(p.timer); p.reject(error); } this.pending.clear();
  }
  call<T>(action: string, fields: object = {}, progress?: (p: P) => void, timeoutMs = 0): Promise<T> {
    if (this.closed) return Promise.reject(new OperationError('WORKER_CLOSED', 'Worker is closed'));
    const requestId = ++this.sequence;
    return new Promise<T>((resolve, reject) => {
      const timer = setTimeout(() => {
        this.pending.delete(requestId); reject(new OperationError('WORKER_TIMEOUT', `Worker timed out during ${action}`));
      }, timeoutMs || 2_147_483_647);
      this.pending.set(requestId, { resolve: value => resolve(value as T), reject, progress, timer });
      try { this.worker.postMessage({ type: this.type, requestId, action, ...fields }); }
      catch (error) { clearTimeout(timer); this.pending.delete(requestId); reject(restoreOperationError(errorDiagnostic(error, 'WORKER_POST_FAILED'))); }
    });
  }
  close() {
    if (this.closed) return; this.closed = true;
    this.rejectAll(new OperationError('WORKER_CLOSED', 'Worker is closed'));
    this.worker.removeEventListener('message', this.receive); this.worker.removeEventListener('error', this.failure);
    this.worker.removeEventListener('messageerror', this.failure); this.worker.terminate();
  }
}
