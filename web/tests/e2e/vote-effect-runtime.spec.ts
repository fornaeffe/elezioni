import { test, expect } from '@playwright/test';
import { commonPoliticsFixture } from '../fixtures/common-politics-input';
import { REFORM } from '../../src/lib/politics/scenario/schema';

const base = process.env.BASE_PATH ?? '';
test('browser environment closes a page without analysis workers', async ({ page }) => {
  await page.goto('data:text/html,<html><body>Browser runtime</body></html>');
  await expect(page.locator('body')).toHaveText('Browser runtime');
});
test('real standalone worker: preparation, cancellation, reload/resume, IndexedDB atomicity and explicit temporary storage', async ({ context, page }) => {
  test.setTimeout(120_000);
  page.on('console', message => console.info(`[browser] ${message.text()}`));
  page.on('pageerror', error => console.info(`[browser error] ${error.message}`));
  context.on('weberror', event => console.info(`[web error] ${event.error().message}`));
  const fixture = await commonPoliticsFixture(REFORM, 'M02');
  fixture.scenario.execution.workers = { kind: 'fixed', count: 2 };
  await context.route('**/constructed/*.json', route => {
    const id = decodeURIComponent(new URL(route.request().url()).pathname.split('/').at(-1)!.replace(/\.json$/, ''));
    const bytes = fixture.bytes.get(id);
    return bytes ? route.fulfill({ body: Buffer.from(bytes), contentType: 'application/json' }) : route.abort();
  });
  await context.route('**/data/reform-2026/fast-share/*.gz', route => {
    const bytes = fixture.original.files.get(new URL(route.request().url()).pathname.split('/').at(-1)!);
    return bytes ? route.fulfill({ body: Buffer.from(bytes), contentType: 'application/octet-stream' }) : route.abort();
  });
  await page.goto(`${base}/`);
  const partial = await page.evaluate(async ({ scenario, base }) => {
    const { createVoteEffectClient } = await import(/* @vite-ignore */ `${base}/src/lib/politics/vote-effect/client.ts`);
    const client = createVoteEffectClient(base);
    console.info('vote-effect prepare requested');
    const prepared = await client.prepare(scenario, 4, undefined, (p: any) => console.info(`prepare ${p.completed}/${p.total}`));
    console.info('vote-effect prepared');
    const destinations = ['camera', 'senato'].map(ch => prepared.catalogue.destinations.find((d: any) => d.location.chamber === ch)!.location);
    let cancellation: Promise<void> | undefined;
    try {
      const partial = await client.start({ id: 'browser-analysis', owner: 'browser', destinations, increment: { kind: 'manual', votes: 1 } }, (p: any) => {
        console.info(`${p.phase} ${p.completed}/${p.total}`);
        if (p.phase === 'analysis' && p.completed === 1 && !cancellation) cancellation = client.cancel();
      });
      await cancellation;
      return { phase: partial.phase, processed: partial.statistics.processed, requested: partial.statistics.requested, reuse: prepared.preparation.reuse };
    } finally { await client.close(); }
  }, { scenario: fixture.scenario, base });
  expect(partial.phase).toBe('analysis'); expect(partial.processed).toBeGreaterThanOrEqual(1); expect(partial.processed).toBeLessThan(4); expect(partial.requested).toBe(4);
  await page.reload();
  const result = await page.evaluate(async base => {
    const { createVoteEffectClient } = await import(/* @vite-ignore */ `${base}/src/lib/politics/vote-effect/client.ts`);
    const { IndexedDBVoteEffectStore } = await import(/* @vite-ignore */ `${base}/src/lib/politics/vote-effect/store.ts`);
    const { sealSession, verifySession } = await import(/* @vite-ignore */ `${base}/src/lib/politics/vote-effect/session.ts`);
    const client = createVoteEffectClient(base);
    const store = new IndexedDBVoteEffectStore();
    try {
      const loaded = await client.load('browser-analysis', 'browser');
      const complete = await client.resume('browser-analysis', 'browser');
      const listed = await client.list('browser');
      const evidence = await client.evidence('browser-analysis', 'browser', 'analysis', 0, 2);
      const nextEvidence = await client.evidence('browser-analysis', 'browser', 'analysis', evidence.nextAfter, 2);
      const saved = await store.read('browser-analysis', 'browser'); await verifySession(saved);
      const { sha256: _old, ...body } = saved.session, next = await sealSession({ ...body, revision: body.revision + 1 });
      const originalAdd = IDBObjectStore.prototype.add;
      let quotaCode = '';
      try {
        IDBObjectStore.prototype.add = function(...args) {
          if (this.name === 'evidence') throw new DOMException('Injected storage quota', 'QuotaExceededError');
          return originalAdd.apply(this, args);
        };
        await store.commit(body.revision, next, { simulation: 5, phase: 'analysis', diagnostics: [], timings: {}, previousHash: '', sha256: '' });
      } catch (error: any) { quotaCode = error.code; }
      finally { IDBObjectStore.prototype.add = originalAdd; }
      const afterQuota = await store.read('browser-analysis', 'browser');
      await verifySession(afterQuota);
      await store.commit(body.revision, next);
      let staleCode = '';
      try { await store.commit(body.revision, next); } catch (error: any) { staleCode = error.code; }
      await client.storage('temporary', { id: 'browser-analysis', owner: 'browser' });
      const temporary = await client.load('browser-analysis', 'browser');
      await client.delete('browser-analysis', 'browser');
      const temporaryCount = (await client.list('browser')).length;
      await client.storage('persistent');
      const durable = await client.load('browser-analysis', 'browser');
      await client.delete('browser-analysis', 'browser');
      const remaining = await store.list('browser');
      return { loaded: loaded.statistics.processed, complete: complete.statistics.processed, requested: complete.statistics.requested,
        quotaCode, atomic: afterQuota.session.revision === body.revision, staleCode, temporary: temporary.statistics.processed,
        temporaryCount, durable: durable.statistics.processed, remaining: remaining.length, listed: listed.length,
        evidence: [...evidence.rows, ...nextEvidence.rows].map((e: any) => e.simulation) };
    } finally { await client.close(); store.close(); }
  }, base);
  expect(result).toEqual({ loaded: partial.processed, complete: 4, requested: 4, quotaCode: 'VOTE_EFFECT_STORAGE_QUOTA', atomic: true,
    staleCode: 'VOTE_EFFECT_STALE_COMMIT', temporary: 4, temporaryCount: 0, durable: 4, remaining: 0, listed: 1, evidence: [1, 2, 3, 4] });
});
