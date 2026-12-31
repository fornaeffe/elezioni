import { test, expect, type CDPSession } from '@playwright/test';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { join } from 'node:path';
import { appendFile, readFile, writeFile, rename } from 'node:fs/promises';
import { performance } from 'node:perf_hooks';
import authored from '../../../data/politics-default-scenario.json' with { type: 'json' };
import { errorDiagnostic } from '../../src/lib/core/operation-error';
import type { VoteEffectSessionView, VoteEffectCommitEvidence } from '../../src/lib/politics/vote-effect/session';
import type { VoteEffectEvidencePage } from '../../src/lib/politics/vote-effect/store';
import { voteEffectCounterparts } from '../../src/lib/politics/vote-effect/geography';
import { inspectVoteEffectScenario } from '../../src/lib/politics/vote-effect/inspection';
import { resultTablesToCsv } from '../../src/lib/core/result-export';
import { voteEffectResultTables } from '../../src/lib/politics/vote-effect/result-tables';
import { baselineColleges, voteEffectBaselineScenario, voteEffectCampaignFiles, voteEffectCampaignSettings,
  VoteEffectCampaignEvidence, voteEffectCampaignEvents } from '../../scripts/acceptance/vote-effect-campaign';
import { installVoteEffectCampaignProbe, type VoteEffectCampaignProbe } from '../fixtures/vote-effect-campaign-probe';
import { voteEffectSetupDiagnostic, waitForVoteEffectControl } from '../fixtures/vote-effect-campaign-setup';
import { commonPoliticsFixture } from '../fixtures/common-politics-input';
import { REFORM } from '../../src/lib/politics/scenario/schema';

const execute = promisify(execFile), settings = voteEffectCampaignSettings();
type Pulse = Omit<VoteEffectCampaignProbe, 'request' | 'result'> & { hasResult: boolean };
async function bounded<T>(task: Promise<T>, ms = 30000): Promise<T> {
  let timer: ReturnType<typeof setTimeout>;
  try { return await Promise.race([task, new Promise<never>((_, reject) => { timer = setTimeout(() => reject(new Error('Browser measurement request timed out')), ms); })]); }
  finally { clearTimeout(timer!); }
}
async function json(path: string, value: unknown) {
  await writeFile(path + '.tmp', JSON.stringify(value, null, 2) + '\n'); await rename(path + '.tmp', path);
}
async function memorySample(root: CDPSession) {
  const info: { processInfo: { id: number; type: string; cpuTime: number }[] } = await root.send('SystemInfo.getProcessInfo');
  const ids = info.processInfo.map(p => p.id);
  if (!ids.length || !ids.every(n => Number.isSafeInteger(n) && n > 0)) throw new Error('Missing browser process IDs');
  if (!process.env.SystemRoot) throw new Error('Windows SystemRoot is unavailable');
  const shell = join(process.env.SystemRoot, 'System32', 'WindowsPowerShell', 'v1.0', 'powershell.exe');
  const result = await execute(shell, ['-NoProfile', '-NonInteractive', '-Command',
    `$veOs=Get-CimInstance Win32_OperatingSystem; $veProcesses=@(Get-Process -Id ${ids.join(',')} -ErrorAction SilentlyContinue | Select-Object Id,PrivateMemorySize64,WorkingSet64); @{processes=$veProcesses;freePhysicalBytes=([double]$veOs.FreePhysicalMemory*1024);totalPhysicalBytes=([double]$veOs.TotalVisibleMemorySize*1024)} | ConvertTo-Json -Depth 4 -Compress`],
  { windowsHide: true, timeout: 10000 });
  const native: { processes: { Id: number; PrivateMemorySize64: number; WorkingSet64: number }[]; freePhysicalBytes: number; totalPhysicalBytes: number } = JSON.parse(result.stdout);
  if (!native.processes.length) throw new Error('No Chrome processes could be sampled');
  const processes = native.processes.map(p => ({ pid: p.Id, privateBytes: p.PrivateMemorySize64, workingSetBytes: p.WorkingSet64,
    type: info.processInfo.find(i => i.id === p.Id)?.type ?? 'exited', cpuSeconds: info.processInfo.find(i => i.id === p.Id)?.cpuTime ?? null }));
  return { processes, freePhysicalBytes: native.freePhysicalBytes, totalPhysicalBytes: native.totalPhysicalBytes,
    privateBytes: processes.reduce((n, p) => n + p.privateBytes, 0), workingSetBytes: processes.reduce((n, p) => n + p.workingSetBytes, 0),
    rendererPrivateBytes: processes.filter(p => p.type === 'renderer').reduce((n, p) => n + p.privateBytes, 0) };
}

test('one measured reform/M02 vote-effect baseline through the real static page', async ({ playwright }) => {
  const files = voteEffectCampaignFiles(process.env.VE_RESOURCE_RUN_DIR!), initial = JSON.parse(await readFile(files.summary, 'utf8'));
  const started = performance.now(), evidence = new VoteEffectCampaignEvidence(), pageErrors: unknown[] = [];
  let context: Awaited<ReturnType<typeof playwright.chromium.launchPersistentContext>> | undefined;
  let page: Awaited<ReturnType<NonNullable<typeof context>['newPage']>> | undefined;
  let pulse: Pulse | null = null, result: VoteEffectSessionView | null = null, failure: unknown = null;
  let inspectionMs: number | null = null, computationMs: number | null = null, resultReadMs: number | null = null;
  let evidenceReadMs: number | null = null, cache: unknown = null, browser: unknown = null, crashed = false;
  let setupDiagnostic: Awaited<ReturnType<typeof voteEffectSetupDiagnostic>> | null = null;
  let peakPrivateBytes: number | null = null, peakWorkingSetBytes: number | null = null, minimumFreeBytes: number | null = null;
  const memoryByPhase: Record<string, { samples: number; peakPrivateBytes: number; peakWorkingSetBytes: number; minimumFreeBytes: number }> = {};
  let sampleCount = 0, lastSaved = -Infinity, lastLog = -Infinity, lastPhase = '';
  let state: 'running' | 'completed' | 'failed' = 'running';
  const save = async () => {
    const outcome = evidence.summary(), record = { schemaVersion: 1, state, smoke: settings.smoke, preflight: settings.preflight, settings, browser, git: initial.git, build: initial.build,
      elapsedMs: performance.now() - started, inspectionMs, computationMs, resultReadMs, evidenceReadMs,
      preparationMs: pulse?.preparationMs ?? null, executionMs: pulse?.executionMs ?? null,
      preparation: pulse?.preparation ?? null, progress: pulse?.progress ?? null, id: pulse?.id ?? null,
      owner: pulse?.owner ?? null, exportedMembership: evidence.ids, diagnosticMembership: evidence.diagnostics,
      outcome, cache, memory: { sampleCount, peakPrivateBytes, peakWorkingSetBytes, minimumFreeBytes, byPhase: memoryByPhase,
        scope: 'Explicit calculation start through analysis reply; post-run result read/export is timed separately, not continuously memory-sampled' },
      pageErrors, failure, setupDiagnostic, operationError: pulse?.error ?? null, cancellationLatencyMs: null, resumeLatencyMs: null,
      unmeasured: ['Cancellation/resume latency: uninterrupted baseline; no extra national run', 'Function-level CPU profiles: follow-up optimization research'],
      qualification: 'Worker durations are sums of measured wall durations, not CPU time and not additive to pool wall time. Memory is sampled for the isolated Chrome process set including native allocations; shared working sets may overlap; peaks are not guaranteed maxima. Cache sizes are origin usage estimates and logical retained bytes, not exact per-database disk sizes.',
      ...files };
    await json(files.receipt, record);
    await json(files.summary, { ...initial, status: state, elapsedMs: record.elapsedMs, smoke: settings.smoke, preflight: settings.preflight,
      setupDiagnostic, operationError: pulse?.error ?? null, inspectionMs,
      requested: settings.simulations, workers: pulse?.progress?.measurements?.workers ?? null,
      phase: pulse?.phase ?? 'setup', completed: result?.statistics?.processed ?? pulse?.progress?.completed ?? null,
      h: result?.statistics?.increment ?? null, previouslyObservedH: settings.smoke ? null : 1000,
      sameHAsUserReport: settings.smoke || !result?.statistics ? null : result.statistics.increment === 1000,
      preparationMs: record.preparationMs, computationMs, phaseMeasurements: pulse?.progress?.measurements ?? null,
      memory: record.memory, cache, exportedEvidence: { ...outcome, workerTime: undefined },
      eventCounts: result?.statistics?.alternatives.map(a => ({ listId: a.listId,
        cellsWithObservedChanges: a.measures.filter(m => m.positive.events + m.negative.events > 0).length,
        maximumObservedPositive: Math.max(...a.measures.map(m => m.positive.events)),
        maximumObservedNegative: Math.max(...a.measures.map(m => m.negative.events)),
        minimumExactPairs: Math.min(...a.measures.map(m => m.exactPairs)) })) ?? null,
      pageErrorCount: pageErrors.length, failure, ...files });
  };
  const readPulse = async () => bounded(page!.evaluate(() => {
    const { result, request: _request, ...state } = window.__voteEffectCampaign;
    return { ...state, hasResult: Boolean(result) };
  }));
  const exportEvidence = async () => {
    const begin = performance.now();
    for (const phase of ['planning', 'analysis'] as const) {
      let after = evidence.ids[phase].length;
      for (;;) {
        const batch = await bounded(page!.evaluate(async ({ phase, after }) => {
          const p = window.__voteEffectCampaign;
          return await p.request('evidence', { id: p.id, owner: p.owner, phase, after, limit: 32 }) as VoteEffectEvidencePage;
        }, { phase, after }));
        for (const row of batch.rows) { evidence.add(row as VoteEffectCommitEvidence); await appendFile(files.evidence, JSON.stringify(row) + '\n'); }
        if (batch.nextAfter === null) break; after = batch.nextAfter;
      }
    }
    evidenceReadMs = performance.now() - begin;
  };
  try {
    await save();
    if (process.platform !== 'win32') throw new Error('This baseline requires Windows process-memory sampling');
    const fixture = settings.smoke ? await commonPoliticsFixture(REFORM, 'M02') : null;
    const scenario = voteEffectBaselineScenario(fixture?.scenario ?? authored, settings.simulations, settings.workers);
    await json(files.scenario, scenario);
    context = await playwright.chromium.launchPersistentContext(files.profile, { channel: process.env.PLAYWRIGHT_CHANNEL ?? 'chrome', headless: true,
      viewport: { width: 1280, height: 900 }, acceptDownloads: true });
    await context.addInitScript(installVoteEffectCampaignProbe);
    if (fixture) {
      await context.route('**/constructed/*.json', r => {
        const id = decodeURIComponent(new URL(r.request().url()).pathname.split('/').at(-1)!.replace(/\.json$/, ''));
        const bytes = fixture.bytes.get(id); return bytes ? r.fulfill({ contentType: 'application/json', body: Buffer.from(bytes) }) : r.abort();
      });
      await context.route('**/data/reform-2026/fast-share/*.gz', r => {
        const bytes = fixture.original.files.get(new URL(r.request().url()).pathname.split('/').at(-1)!);
        return bytes ? r.fulfill({ contentType: 'application/octet-stream', body: Buffer.from(bytes) }) : r.abort();
      });
    }
    page = context.pages()[0] ?? await context.newPage();
    page.on('crash', () => { crashed = true; }); page.on('pageerror', e => pageErrors.push(errorDiagnostic(e, 'CAMPAIGN_PAGE_ERROR')));
    const chrome = context.browser(); if (!chrome) throw new Error('Chromium browser handle is unavailable');
    const root = await chrome.newBrowserCDPSession();
    // Fail before fitting if OS-level measurements are unavailable. Windows
    // PowerShell is part of Windows; do not require a separate PowerShell 7 install.
    await memorySample(root);
    await page.goto(`http://127.0.0.1:${settings.port}${settings.base}/politics/vote-effect/`);
    browser = { version: chrome.version(), node: process.version, hints: await page.evaluate(() => ({ hardwareConcurrency: navigator.hardwareConcurrency,
      deviceMemory: (navigator as Navigator & { deviceMemory?: number }).deviceMemory ?? null, userAgent: navigator.userAgent })) };
    setupDiagnostic = await waitForVoteEffectControl(page, 'initialization');
    pulse = await readPulse(); await save();
    const inspectionStarted = performance.now();
    await page.getByLabel('Importa scenario politico', { exact: true }).setInputFiles(files.scenario);
    setupDiagnostic = await waitForVoteEffectControl(page, 'inspection');
    inspectionMs = performance.now() - inspectionStarted;
    // Fixture metadata is inspected in Node; national selection is explicit,
    // matching Luca's Emilia-Romagna P01 pair rather than an arbitrary first row.
    let codes = baselineColleges;
    if (fixture) {
      const inspected = await inspectVoteEffectScenario(scenario, fixture.readers), camera = inspected.catalogue.destinations.find(d => d.location.chamber === 'camera')!;
      const senate = voteEffectCounterparts(inspected.catalogue, camera.location).candidates[0];
      codes = { camera: camera.location.code, senato: senate.location.code };
    }
    for (const ch of ['camera', 'senato'] as const) {
      const control = page.getByLabel(`Collegio ${ch === 'camera' ? 'Camera' : 'Senato'}`, { exact: true });
      const value = await control.locator('option').evaluateAll((options, code) => options.map(o => (o as HTMLOptionElement).value)
        .find(v => v && JSON.parse(v).at(-1) === code), codes[ch]);
      if (!value) throw new Error(`Missing exact campaign college: ${ch}/${codes[ch]}`);
      await control.selectOption(value);
    }
    await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill(String(settings.simulations));
    await expect(page.getByLabel('Rami dell’intervento', { exact: true })).toHaveValue('joint');
    await expect(page.getByLabel('Scelta dell’incremento', { exact: true })).toHaveValue('automatic');
    if (settings.preflight) {
      pulse = await readPulse();
      expect(pulse.phase).toBe('scenario-ready'); expect(pulse.preparation).toBeNull(); expect(pulse.id).toBeNull(); expect(pulse.hasResult).toBe(false);
      state = 'completed'; return;
    }
    const computationStarted = performance.now();
    await page.getByRole('button', { name: 'Avvia analisi', exact: true }).click();
    for (;;) {
      if (crashed) throw new Error('Chrome renderer crashed; inspect samples and the retained profile');
      if (performance.now() - started > settings.timeoutMs) throw new Error('Campaign wall-time budget exceeded');
      pulse = await readPulse();
      const sample = { elapsedMs: performance.now() - started, phase: pulse.phase, progress: pulse.progress, ...await memorySample(root) };
      await appendFile(files.samples, JSON.stringify(sample) + '\n'); sampleCount++;
      peakPrivateBytes = Math.max(peakPrivateBytes ?? 0, sample.privateBytes);
      peakWorkingSetBytes = Math.max(peakWorkingSetBytes ?? 0, sample.workingSetBytes);
      minimumFreeBytes = Math.min(minimumFreeBytes ?? Infinity, sample.freePhysicalBytes);
      const phaseMemory = memoryByPhase[pulse.phase] ?? { samples: 0, peakPrivateBytes: 0, peakWorkingSetBytes: 0, minimumFreeBytes: Infinity };
      phaseMemory.samples++; phaseMemory.peakPrivateBytes = Math.max(phaseMemory.peakPrivateBytes, sample.privateBytes);
      phaseMemory.peakWorkingSetBytes = Math.max(phaseMemory.peakWorkingSetBytes, sample.workingSetBytes);
      phaseMemory.minimumFreeBytes = Math.min(phaseMemory.minimumFreeBytes, sample.freePhysicalBytes); memoryByPhase[pulse.phase] = phaseMemory;
      if (performance.now() - lastLog >= 60000 || pulse.phase !== lastPhase) {
        console.log(`[campaign] ${pulse.phase}; ${pulse.progress ? `${pulse.progress.completed}/${pulse.progress.total}` : 'counter unavailable'}; elapsed=${Math.round(sample.elapsedMs / 1000)}s; Chrome private=${(sample.privateBytes / 1024 ** 3).toFixed(2)}GiB; free RAM=${(sample.freePhysicalBytes / 1024 ** 3).toFixed(2)}GiB`);
        lastLog = performance.now(); lastPhase = pulse.phase;
      }
      if (performance.now() - lastSaved >= 30000) { await save(); lastSaved = performance.now(); }
      if (pulse.error) throw new Error(`${pulse.error.code}: ${pulse.error.message}`);
      if (pageErrors.length) throw new Error('Uncaught page errors; full diagnostics are in the receipt');
      if (pulse.hasResult) break;
      await new Promise(resolve => setTimeout(resolve, settings.sampleMs));
    }
    computationMs = performance.now() - computationStarted;
    await expect(page.getByRole('button', { name: 'Avvia analisi', exact: true })).toBeEnabled({ timeout: 60000 });
    result = await page.evaluate(() => window.__voteEffectCampaign.result);
    if (!result) throw new Error('Missing final analysis view');
    await json(files.result, result);
    const readStarted = performance.now();
    await bounded(page.evaluate(async () => { const p = window.__voteEffectCampaign; await p.request('load', { id: p.id, owner: p.owner }); }));
    resultReadMs = performance.now() - readStarted;
    await exportEvidence();
    const events = voteEffectCampaignEvents(result); await json(files.result, { ...result, observedEvents: events });
    await writeFile(files.csv, resultTablesToCsv(voteEffectResultTables(result, {})));
    cache = await page.evaluate(async () => {
      const estimate = await navigator.storage.estimate();
      const db = await new Promise<IDBDatabase>((resolve, reject) => { const r = indexedDB.open('elezioni-vote-effect-v1'); r.onsuccess = () => resolve(r.result); r.onerror = () => reject(r.error); });
      const stores: Record<string, { records: number; logicalBytes: number }> = {};
      // Size metadata and numeric buffers without JSON-expanding a checkpoint.
      const bytes = (value: unknown, seen = new WeakSet<object>()): number => {
        if (value === null || value === undefined) return 0;
        if (typeof value === 'string') return value.length * 2;
        if (typeof value === 'number') return 8; if (typeof value === 'boolean') return 4;
        if (typeof value !== 'object' || seen.has(value)) return 0; seen.add(value);
        if (ArrayBuffer.isView(value)) return value.byteLength;
        if (value instanceof ArrayBuffer) return value.byteLength;
        if (Array.isArray(value)) return value.reduce((n, v) => n + bytes(v, seen), 0);
        return Object.entries(value).reduce((n, [k, v]) => n + k.length * 2 + bytes(v, seen), 0);
      };
      try { for (const name of db.objectStoreNames) stores[name] = await new Promise((resolve, reject) => {
        const r = db.transaction(name).objectStore(name).openCursor(); let records = 0, logicalBytes = 0;
        r.onerror = () => reject(r.error); r.onsuccess = () => { const c = r.result;
          if (!c) return resolve({ records, logicalBytes }); records++; logicalBytes += bytes(c.value); c.continue(); };
      }); } finally { db.close(); }
      return { origin: { usage: estimate.usage ?? null, quota: estimate.quota ?? null }, stores };
    });
    expect(result.phase).toBe('complete'); expect(result.statistics?.processed).toBe(settings.simulations);
    expect(evidence.ids.planning).toEqual(Array.from({ length: settings.simulations }, (_, i) => i + 1));
    expect(evidence.ids.analysis).toEqual(evidence.ids.planning);
    expect(pulse.progress?.measurements?.workers).toEqual({ planning: settings.workers, analysis: settings.workers });
    expect(sampleCount).toBeGreaterThan(0); expect(pageErrors).toEqual([]);
    state = 'completed';
  } catch (error) {
    failure = errorDiagnostic(error, 'VOTE_EFFECT_CAMPAIGN_FAILED'); state = 'failed';
    if (page && !crashed) try { pulse = await readPulse(); setupDiagnostic = await bounded(voteEffectSetupDiagnostic(page)); }
    catch { /* Preserve the original failure if the page itself cannot respond. */ }
    // Ask for a durable prefix, never rerun IDs or silently switch persistence.
    if (page && !crashed && pulse?.id) try {
      await bounded(page.evaluate(async () => { await window.__voteEffectCampaign.request('cancel'); }), 10000);
      for (let attempt = 0; attempt < 3; attempt++) {
        await new Promise(resolve => setTimeout(resolve, 1000));
        try {
          result = await bounded(page.evaluate(async () => { const p = window.__voteEffectCampaign;
            return await p.request('load', { id: p.id, owner: p.owner }) as VoteEffectSessionView; }), 10000);
          break;
        } catch { /* Active scrutiny must reach a cooperative checkpoint. */ }
      }
      if (result) { await json(files.result, result); await exportEvidence(); }
    } catch (recovery) { pageErrors.push(errorDiagnostic(recovery, 'VOTE_EFFECT_CAMPAIGN_RECOVERY_FAILED')); }
    throw error;
  } finally {
    await save();
    await context?.close();
    console.log(`[campaign] ${state}; summary=${files.summary}; profile=${files.profile}`);
  }
});
