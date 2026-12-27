import { expect, it } from 'vitest';
import { ResultServiceClient } from './result-service-client';

it('keeps requests pending through progress and isolates concurrent request IDs', async () => {
  class Transport extends EventTarget { postMessage() {} terminate() {} }
  const transport = new Transport(), client = new ResultServiceClient(transport as unknown as Worker), seen: unknown[] = [];
  const first = client.call('export', { resultId: 'a', owner: 'owner' }, p => seen.push(p));
  const second = client.call('import', { resultId: 'b', owner: 'owner' });
  const progress = { phase: 'exporting', completed: 12, total: 30 };
  transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service-progress', requestId: 1, progress } }));
  transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service', requestId: 2, ok: true, data: 'second' } }));
  expect(await second).toBe('second'); expect(seen).toEqual([progress]);
  transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service', requestId: 1, ok: true, data: 'first' } }));
  expect(await first).toBe('first'); client.close();
});

it('routes certified majority updates independently of archive progress and ignores late events', async () => {
  class Transport extends EventTarget { postMessage() {} terminate() {} }
  const transport = new Transport(), client = new ResultServiceClient(transport as unknown as Worker), seen: unknown[] = [];
  const search = client.searchMajorities({ resultId: 'a', owner: 'owner' }, u => seen.push(u));
  const other = client.searchMajorities({ resultId: 'b', owner: 'owner' }, u => seen.push(['other', u]));
  const update = { phase: 'searching', evaluated: 10, found: 0, proposals: [] };
  const send = (requestId: number) => transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service-majorities', requestId, update } }));
  send(1); send(2);
  expect(seen).toEqual([update, ['other', update]]);
  transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service', requestId: 1, ok: true, data: 'done' } }));
  expect(await search).toBe('done'); send(1);
  expect(seen).toHaveLength(2);
  transport.dispatchEvent(new MessageEvent('message', { data: { type: 'result-service', requestId: 2, ok: true, data: 'other' } }));
  expect(await other).toBe('other'); client.close();
});
