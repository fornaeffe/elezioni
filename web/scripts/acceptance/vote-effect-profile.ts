/** Bounded diagnostic replay, never an acceptance campaign. N and h are explicit
 * and independent of the selected IDs. Full profiles/evidence stay on disk. */
import { Session } from 'node:inspector/promises';
import { PerformanceObserver } from 'node:perf_hooks';
import { createHash } from 'node:crypto';
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { implementationKey } from '../data-preparation/fast-share-release-io';
import { parsePoliticsScenario } from '../../src/lib/politics/scenario/validation';
import { preparePoliticsExecution } from '../../src/lib/politics/execution/prepare';
import { buildVoteEffectCatalogue } from '../../src/lib/politics/vote-effect/geography';
import { createVoteEffectRequest, createVoteEffectSnapshot } from '../../src/lib/politics/vote-effect/snapshot';
import { perturbVoteEffectInput, voteEffectBallotCounts } from '../../src/lib/politics/vote-effect/perturbation';
import { requireVoteEffectIncrement } from '../../src/lib/politics/vote-effect/planning';
import { runPoliticsSimulation } from '../../src/lib/politics/simulation-scrutiny';
import { structuredHash } from '../../src/lib/core/structured-hash';
import { REFORM } from '../../src/lib/politics/scenario/schema';
import type { SeatTableBundle } from '../../src/lib/politics/reform-2026/endowments';
import type { RosatellumSeats } from '../../src/lib/politics/execution/rosatellum';

const args = process.argv.slice(2), options = new Map<string, string>();
for (let i = 0; i < args.length; i += 2) {
  if (!['--scenario', '--output', '--ids', '--h', '--camera', '--senato'].includes(args[i]) || !args[i + 1] || options.has(args[i]))
    throw new Error('Supply --scenario FILE --output DIRECTORY --ids 1,2 --h 1000 [--camera CODE --senato CODE]');
  options.set(args[i], args[i + 1]);
}
const required = (key: string) => { const value = options.get(key); if (!value) throw new Error(`Missing ${key}`); return value; };
const root = fileURLToPath(new URL('../../../', import.meta.url));
const scenario = parsePoliticsScenario(JSON.parse(await readFile(resolve(required('--scenario')), 'utf8')));
const ids = required('--ids').split(',').map(Number), increment = requireVoteEffectIncrement(Number(required('--h')));
if (!ids.length || ids.length > 5 || new Set(ids).size !== ids.length || ids.some(id => !Number.isSafeInteger(id) || id < 1 || id > scenario.execution.simulations))
  throw new Error('Select one to five distinct IDs from the unchanged scenario');
const directory = resolve(required('--output'));
await mkdir(directory, { recursive: false });
const summaryFile = resolve(directory, 'profile.summary.json');
const implementationId = await implementationKey(root, 'web/src/lib/workers/politics-compute.ts');
const digest = (value: unknown) => createHash('sha256').update(JSON.stringify(value)).digest('hex');
const summary = { schemaVersion: 1, status: 'running', implementationId, scenario: resolve(required('--scenario')),
  scenarioSha256: digest(scenario), requested: scenario.execution.simulations, ids, increment,
  scope: 'Single Node process, selected IDs; no pool, browser transfer or IndexedDB timings. Profiles include instrumentation overhead.',
  preparationMs: 0, gc: { count: 0, durationMs: 0 }, rows: [] as object[], error: null as string | null };
const save = () => writeFile(summaryFile, JSON.stringify(summary, null, 2) + '\n');
await save();
try {
  console.log(`[profile] preparing N=${summary.requested}, IDs=${ids.join(',')}, h=${increment}; ${summaryFile}`);
  const started = performance.now();
  const read = async (path: string) => new Uint8Array(await readFile(resolve(root, 'web/static', path)));
  const prepared = await preparePoliticsExecution(scenario, { implementationId, asset: pin => read(pin.uri),
    sourceChunk: path => read('data/reform-2026/fast-share/' + path) });
  summary.preparationMs = performance.now() - started;
  const context = prepared.analysisContext, law = scenario.selection.scrutiny.id;
  const catalogue = buildVoteEffectCatalogue(scenario, context.geography, law === REFORM
    ? { law, seats: context.seats as SeatTableBundle } : { law, seats: context.seats as RosatellumSeats });
  const destinations = (scenario.renewal === 'joint' ? ['camera', 'senato'] as const : [scenario.renewal]).map(chamber => {
    const code = options.get(`--${chamber}`) ?? `${chamber}:P:080001`;
    const destination = catalogue.destinations.find(d => d.location.chamber === chamber && d.location.code === code);
    if (!destination) throw new Error(`Unknown ${chamber} destination ${code}`);
    return destination.location;
  });
  const request = await createVoteEffectRequest(await createVoteEffectSnapshot(scenario, context.domain, summary.requested), catalogue,
    { id: 'diagnostic-replay', owner: 'node-profile', destinations, increment: { kind: 'manual', votes: increment } });
  const session = new Session(); session.connect();
  const observer = new PerformanceObserver(list => { for (const e of list.getEntries()) { summary.gc.count++; summary.gc.durationMs += e.duration; } });
  observer.observe({ entryTypes: ['gc'] });
  await session.post('Profiler.enable'); await session.post('Profiler.start');
  await session.post('HeapProfiler.startSampling', { samplingInterval: 32768, includeObjectsCollectedByMajorGC: true, includeObjectsCollectedByMinorGC: true });
  try {
    for (const id of ids) {
      const stageMs: Record<string, number> = {};
      const measure = <T>(name: string, fn: () => T): T => { const start = performance.now(); try { return fn(); } finally { stageMs[name] = performance.now() - start; } };
      const memoryBefore = process.memoryUsage();
      const generated = prepared.generate(id, (stage, ms) => { stageMs[stage] = ms; });
      measure('physical-counts', () => voteEffectBallotCounts(request, generated.request, generated.votes.counts));
      const inputSha256 = digest(generated.request);
      const base = measure('base', () => runPoliticsSimulation(generated.request));
      const alternatives = request.selection.alternatives.filter(a => !a.issues.length).map(a => {
        const input = measure(`perturb:${a.listId}`, () => perturbVoteEffectInput(request, generated.request, a.listId, increment, generated.votes.counts));
        const result = measure(`scrutiny:${a.listId}`, () => runPoliticsSimulation(input));
        return { listId: a.listId, inputSha256: digest(input), resultSha256: digest(result) };
      });
      measure('transport-clone', () => structuredClone(prepared.computeInputs));
      const hashStarted = performance.now(); await structuredHash(prepared.computeInputs); stageMs.hash = performance.now() - hashStarted;
      summary.rows.push({ id, stageMs, memoryBefore, memoryAfter: process.memoryUsage(), inputSha256, resultSha256: digest(base), alternatives });
      await new Promise<void>(done => setImmediate(done)); await save();
      console.log(`[profile] ID=${id}; alternatives=${alternatives.length}; votes=${stageMs.votes.toFixed(0)}ms; base=${stageMs.base.toFixed(0)}ms`);
    }
  } finally {
    const cpu = await session.post('Profiler.stop'), heap = await session.post('HeapProfiler.stopSampling');
    await writeFile(resolve(directory, 'compute.cpuprofile'), JSON.stringify(cpu.profile));
    await writeFile(resolve(directory, 'allocations.heapprofile'), JSON.stringify(heap.profile));
    observer.disconnect(); session.disconnect();
  }
  summary.status = 'completed';
} catch (error) {
  summary.status = 'failed'; summary.error = error instanceof Error ? error.stack ?? error.message : String(error); process.exitCode = 1;
} finally { await save(); console.log(`[profile] ${summary.status}; ${summaryFile}`); }
