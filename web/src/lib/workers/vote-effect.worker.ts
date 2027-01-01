import { PoliticsClient } from '../politics/execution/client';
import { VoteEffectExecution } from '../politics/vote-effect/execution';
import { VoteEffectComputeClient } from '../politics/vote-effect/compute-client';
import { prepareVoteEffectSource } from '../politics/vote-effect/preparation';
import { IndexedDBVoteEffectStore, MemoryVoteEffectStore, type VoteEffectStore } from '../politics/vote-effect/store';
import { verifySession, voteEffectSessionView, voteEffectSessionSummary } from '../politics/vote-effect/session';
import { inspectVoteEffectScenario } from '../politics/vote-effect/inspection';
import { commonPoliticsImplementation } from '../politics/execution/build';
import type { VoteEffectTaskRequest } from '../politics/vote-effect/protocol';
import { errorDiagnostic } from '../core/operation-error';
import { voteEffectError } from '../politics/vote-effect/contract';

const persistent = new IndexedDBVoteEffectStore();
let store: VoteEffectStore = persistent;
let basePath = '', preparation: PoliticsClient | undefined, active = false;
let inspection: AbortController | undefined;
const owned = new Set<VoteEffectComputeClient>();
let progress: (detail: { completed: number; total: number }) => void = () => undefined;
const createExecution = () => new VoteEffectExecution(store, async (scenario, source, strict) => {
  const worker = new Worker(new URL('./politics-workspace.worker.ts', import.meta.url), { type: 'module' });
  const client = new PoliticsClient(worker, basePath); preparation = client;
  client.onPreparationProgress = (_detail, completed, total) => progress({ completed, total });
  try { return await prepareVoteEffectSource(client, scenario, source, strict); }
  finally { await client.close(); if (preparation === client) preparation = undefined; }
}, () => {
  const client = new VoteEffectComputeClient(new Worker(new URL('./vote-effect-compute.worker.ts', import.meta.url), { type: 'module' }));
  owned.add(client); const close = client.close.bind(client);
  client.close = () => { close(); owned.delete(client); }; return client;
}, navigator);
let execution = createExecution();
self.onmessage = (event: MessageEvent<VoteEffectTaskRequest>) => {
  const m = event.data; if (m.type !== 'vote-effect-task') return;
  const reply = (data: unknown) => self.postMessage({ type: m.type, requestId: m.requestId, ok: true, data });
  if (m.action === 'cancel') { inspection?.abort(); execution.cancel(); void preparation?.cancel().catch(() => undefined); reply(null); return; }
  if (m.action === 'dispose') {
    inspection?.abort(); execution.cancel(); for (const w of owned) w.close(); persistent.close();
    void Promise.resolve(preparation?.close()).finally(() => { reply(null); self.close(); }); return;
  }
  void (async () => {
    if (active) voteEffectError('BUSY', 'Wait for the active analysis operation before changing tasks');
    active = true;
    const started = performance.now();
    const notify = (p: unknown) => self.postMessage({ type: m.type, requestId: m.requestId, progress: p });
    progress = p => notify({ ...p, phase: 'preparation', persistence: store.persistence, elapsedMs: performance.now() - started });
    try {
      if ('basePath' in m) basePath = m.basePath;
      if (m.action === 'inspect') {
        const controller = new AbortController(); inspection = controller;
        if (!commonPoliticsImplementation) voteEffectError('IMPLEMENTATION_MISMATCH', 'Missing common build identity');
        reply(await inspectVoteEffectScenario(m.scenario, { implementationId: commonPoliticsImplementation,
          asset: async pin => {
            const response = await fetch(`${basePath}/${pin.uri.replace(/^\//, '')}`, { signal: controller.signal });
            if (!response.ok) voteEffectError('MISSING_ASSET', `Exact asset unavailable: ${pin.id} (${response.status})`);
            return new Uint8Array(await response.arrayBuffer());
          }, sourceChunk: async () => voteEffectError('INVALID_INSPECTION', 'Scenario inspection must not request original-column chunks') }));
      }
      else if (m.action === 'prepare') reply(await execution.prepare(m.scenario, m.simulations, m.source, m.centralPreview));
      else if (m.action === 'start') reply(await execution.start(m.options, notify));
      else if (m.action === 'resume') reply(await execution.resume(m.id, m.owner, notify));
      else if (m.action === 'load') {
        const saved = await store.read(m.id, m.owner); await verifySession(saved); reply(voteEffectSessionView(saved.session));
      } else if (m.action === 'list') reply((await store.list(m.owner)).map(voteEffectSessionView));
      else if (m.action === 'index') reply((await store.list(m.owner)).map(voteEffectSessionSummary));
      else if (m.action === 'evidence') reply(await store.evidence(m.id, m.owner, m.phase, m.after, m.limit));
      else if (m.action === 'delete') { await store.delete(m.id, m.owner); reply(null); }
      else if (m.action === 'storage') {
        if (m.persistence === 'temporary') {
          const next = new MemoryVoteEffectStore();
          if (m.copy) await next.import(await store.read(m.copy.id, m.copy.owner));
          store = next;
        } else store = persistent;
        execution = createExecution(); reply(null);
      }
    } finally { inspection = undefined; active = false; progress = () => undefined; }
  })().catch(error => self.postMessage({ type: m.type, requestId: m.requestId, ok: false,
    error: errorDiagnostic(error, 'VOTE_EFFECT_EXECUTION_FAILED') }));
};
