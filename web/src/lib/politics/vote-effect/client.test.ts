import { expect, it } from 'vitest';
import { VoteEffectClient } from './client';
import type { VoteEffectTaskRequest } from './protocol';

class TestWorker extends EventTarget {
  messages: VoteEffectTaskRequest[] = []; terminated = false;
  postMessage(m: VoteEffectTaskRequest) {
    this.messages.push(m);
    if (m.action === 'cancel' || m.action === 'dispose') queueMicrotask(() => this.reply(m.requestId, null));
  }
  reply(requestId: number, data: unknown) { this.dispatchEvent(new MessageEvent('message', { data: { type: 'vote-effect-task', requestId, ok: true, data } })); }
  progress(requestId: number) { this.dispatchEvent(new MessageEvent('message', { data: { type: 'vote-effect-task', requestId,
    progress: { phase: 'analysis', completed: 1, total: 3, persistence: 'persistent', elapsedMs: 1 } } })); }
  terminate() { this.terminated = true; }
}
it('ignores stale worker progress, waits for cancelled work and disposes the worker', async () => {
  const worker = new TestWorker(), client = new VoteEffectClient(worker as unknown as Worker, '/elezioni');
  let updates = 0;
  const first = client.resume('one', 'owner', () => updates++), firstId = worker.messages[0].requestId;
  worker.progress(firstId); expect(updates).toBe(1);
  const cancelled = client.cancel(); worker.progress(firstId); expect(updates).toBe(1);
  worker.reply(firstId, { id: 'one' }); await first; await cancelled;
  const second = client.resume('two', 'owner', () => updates++), secondId = worker.messages.at(-1)!.requestId;
  worker.progress(firstId); worker.reply(firstId, { id: 'old' }); expect(updates).toBe(1);
  worker.progress(secondId); expect(updates).toBe(2); worker.reply(secondId, { id: 'two' });
  expect((await second).id).toBe('two');
  expect(worker.messages[0]).toMatchObject({ basePath: '/elezioni' });
  client.close(); await new Promise(resolve => setTimeout(resolve, 0)); expect(worker.terminated).toBe(true);
});
