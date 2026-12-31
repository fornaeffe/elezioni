import { expect, it, vi } from 'vitest';
import { PoliticsClient } from './client';

class TestWorker extends EventTarget {
  terminated = 0;
  constructor(private readonly responds: boolean) { super(); }
  postMessage(m: { type: string; action: string; requestId: number }) {
    if (m.action === 'dispose' && this.responds) queueMicrotask(() => this.dispatchEvent(new MessageEvent('message', {
      data: { type: 'politics-task', requestId: m.requestId, ok: true, data: null } })));
  }
  terminate() { this.terminated++; }
}
it.each([true, false])('closes the preparation worker and rejects pending calls (responsive=%s)', async responsive => {
  vi.useFakeTimers();
  try {
    const worker = new TestWorker(responsive), client = new PoliticsClient(worker as unknown as Worker, '/elezioni');
    const pending = client.checkpoint(), rejected = expect(pending).rejects.toThrow('closed');
    const closed = client.close(); expect(client.close()).toBe(closed);
    await vi.advanceTimersByTimeAsync(1000); await closed; await rejected;
    expect(worker.terminated).toBe(1);
    await expect(client.checkpoint()).rejects.toMatchObject({ code: 'POLITICS_WORKER_CLOSED' });
  } finally { vi.useRealTimers(); }
});
