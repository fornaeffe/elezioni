/** Selective profile reader: summaries first; complete evidence stays on disk. */
import { readFile, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import type { Profiler, HeapProfiler } from 'node:inspector';
type Profile = Profiler.Profile;
type SamplingHeapProfile = HeapProfiler.SamplingHeapProfile;

const [beforePath, afterPath, outputPath] = process.argv.slice(2);
if (!beforePath || !afterPath || !outputPath || process.argv.length !== 5)
  throw new Error('Supply BEFORE_DIRECTORY AFTER_DIRECTORY OUTPUT.summary.json');
type Summary = { status: string; scenarioSha256: string; requested: number; increment: number; ids: number[];
  gc: { count: number; durationMs: number }; rows: { id: number; stageMs: Record<string, number>; inputSha256: string;
    resultSha256: string; alternatives: { listId: string; inputSha256: string; resultSha256: string }[] }[] };
const json = async <T>(directory: string, file: string): Promise<T> => JSON.parse(await readFile(resolve(directory, file), 'utf8'));
const before = await json<Summary>(beforePath, 'profile.summary.json'), after = await json<Summary>(afterPath, 'profile.summary.json');
if ([before, after].some(s => s.status !== 'completed') || before.scenarioSha256 !== after.scenarioSha256 ||
    before.requested !== after.requested || before.increment !== after.increment || JSON.stringify(before.ids) !== JSON.stringify(after.ids))
  throw new Error('Compare completed replays of the same snapshot, N, h and IDs');
const totals = (s: Summary) => s.rows.reduce((totals, r) => {
  for (const [key, ms] of Object.entries(r.stageMs)) { const stage = key.split(':')[0]; totals[stage] = (totals[stage] ?? 0) + ms; }
  return totals;
}, {} as Record<string, number>);
const profile = async (directory: string) => {
  const cpu = await json<Profile>(directory, 'compute.cpuprofile'), heap = await json<SamplingHeapProfile>(directory, 'allocations.heapprofile');
  const samples = new Map<number, number>();
  for (const [i, id] of (cpu.samples ?? []).entries()) samples.set(id, (samples.get(id) ?? 0) + (cpu.timeDeltas?.[i] ?? 0));
  const label = (frame: Profile['nodes'][number]['callFrame']) => `${frame.functionName || '(anonymous)'} ${frame.url.split('/').slice(-2).join('/')}`;
  const self = new Map<string, number>(), allocations = new Map<string, number>();
  for (const node of cpu.nodes) { const key = label(node.callFrame); self.set(key, (self.get(key) ?? 0) + (samples.get(node.id) ?? 0) / 1000); }
  const visit = (node: SamplingHeapProfile['head']) => {
    const key = label(node.callFrame); allocations.set(key, (allocations.get(key) ?? 0) + node.selfSize);
    for (const child of node.children) visit(child);
  };
  visit(heap.head);
  const top = (entries: Map<string, number>) => [...entries].sort((a, b) => b[1] - a[1]).slice(0, 20);
  return { selfMs: top(self), sampledAllocationBytes: top(allocations) };
};
const parity = before.rows.map((r, i) => ({ id: r.id, inputs: r.inputSha256 === after.rows[i]?.inputSha256,
  base: r.resultSha256 === after.rows[i]?.resultSha256, alternatives: JSON.stringify(r.alternatives) === JSON.stringify(after.rows[i]?.alternatives) }));
const report = { schemaVersion: 1, before: resolve(beforePath), after: resolve(afterPath),
  scenarioSha256: before.scenarioSha256, requested: before.requested, increment: before.increment, ids: before.ids,
  parity, equivalent: parity.every(r => r.inputs && r.base && r.alternatives),
  timingsMs: { before: totals(before), after: totals(after) }, gc: { before: before.gc, after: after.gc },
  profiles: { before: await profile(beforePath), after: await profile(afterPath) },
  limitation: 'Two instrumented single-process Node replays are diagnostic, not a browser acceptance or a reliable campaign speedup. Heap sampling estimates allocation churn, not retained or peak RAM.' };
await writeFile(resolve(outputPath), JSON.stringify(report, null, 2) + '\n');
console.log(`[profile] equivalent=${report.equivalent}; IDs=${report.ids.length}; ${resolve(outputPath)}`);
if (!report.equivalent) process.exitCode = 1;
