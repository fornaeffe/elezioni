import type { ResultServiceReply, ResultServiceRequest, ResultServiceProgress, ResultServiceMajorities } from '../workers/result-service';
import type { MajoritySearchListener, MajoritySearchResult } from '../politics/majority-search';
import type { ArchiveProgressListener } from './archive-progress';
import { OperationError, restoreOperationError } from './operation-error';

export class ResultServiceClient {
  private sequence = 0;
  private pending = new Map<number, { resolve: (value: unknown) => void; reject: (error: Error) => void; progress?: ArchiveProgressListener; majorities?: MajoritySearchListener }>();
  constructor(readonly worker: Worker) {
    worker.addEventListener('message', this.receive);
    worker.addEventListener('error', this.failure);
    worker.addEventListener('messageerror', this.failure);
  }
  private failure = () => { for (const p of this.pending.values()) p.reject(new Error('Result worker failed')); this.pending.clear(); };
  private receive = (event: MessageEvent<ResultServiceReply | ResultServiceProgress | ResultServiceMajorities>) => {
    if (event.data.type !== 'result-service' && event.data.type !== 'result-service-progress' && event.data.type !== 'result-service-majorities') return;
    const pending = this.pending.get(event.data.requestId); if (!pending) return;
    if (event.data.type === 'result-service-progress') { pending.progress?.(event.data.progress); return; }
    if (event.data.type === 'result-service-majorities') { pending.majorities?.(event.data.update); return; }
    this.pending.delete(event.data.requestId);
    if (event.data.ok) pending.resolve(event.data.data);
    else pending.reject(event.data.error ? restoreOperationError(event.data.error)
      : new OperationError('RESULT_SERVICE_ERROR', 'Result worker failed'));
  };
  call<T>(action: ResultServiceRequest['action'], fields: Omit<ResultServiceRequest, 'action' | 'type' | 'requestId'>, progress?: ArchiveProgressListener): Promise<T> {
    return this.request<T>(action, fields, { progress });
  }
  searchMajorities(fields: Omit<ResultServiceRequest, 'action' | 'type' | 'requestId'>, majorities: MajoritySearchListener): Promise<MajoritySearchResult> {
    return this.request('statistics-majority-suggestions', fields, { majorities });
  }
  private request<T>(action: ResultServiceRequest['action'], fields: Omit<ResultServiceRequest, 'action' | 'type' | 'requestId'>, listeners: { progress?: ArchiveProgressListener; majorities?: MajoritySearchListener }): Promise<T> {
    const requestId = ++this.sequence;
    return new Promise<T>((resolve, reject) => {
      this.pending.set(requestId, { resolve: value => resolve(value as T), reject, ...listeners });
      try { this.worker.postMessage({ ...fields, type: 'result-service', requestId, action } satisfies ResultServiceRequest); }
      catch (error) { this.pending.delete(requestId); reject(error); }
    });
  }
  close() {
    this.worker.removeEventListener('message', this.receive);
    this.worker.removeEventListener('error', this.failure); this.worker.removeEventListener('messageerror', this.failure);
    for (const pending of this.pending.values()) pending.reject(new Error('Result worker closed'));
    this.pending.clear(); this.worker.terminate();
  }
}
