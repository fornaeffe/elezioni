/** Diagnose every production source using the deployment transport policy. */
import { appendFile, mkdir, rename, writeFile } from 'node:fs/promises';
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { resolve } from 'node:path';
import { auditSources, type SourceAuditResult } from './source-audit';
import { workspaceSources } from './workspace-history';
import type { SourceOrigin } from './source-mirrors';

const root = fileURLToPath(new URL('../../../', import.meta.url));
const args = process.argv.slice(2), options = new Map<string, string>();
for (let i = 0; i < args.length; i += 2) {
  const key = args[i], value = args[i + 1];
  if (!['--origin', '--output'].includes(key) || options.has(key) || !value || value.startsWith('--'))
    throw new Error('Use data:sources:audit [--origin mirror|upstream] [--output DIR]');
  options.set(key, value);
}
const origin = options.get('--origin') ?? 'mirror';
if (origin !== 'mirror' && origin !== 'upstream') throw new Error('Audit origin must be mirror or upstream');
const created = new Date().toISOString();
const output = resolve(options.get('--output') ?? resolve(root, 'data/derived/source-audit', created.replaceAll(/[:.]/g, '-')));
const reportPath = resolve(output, 'report.json');
const sources = await workspaceSources(root), started = performance.now();
const report = {
  schemaVersion: 1, status: 'running' as 'running' | 'passed' | 'failed', created,
  revision: execFileSync('git', ['rev-parse', 'HEAD'], { cwd: root, encoding: 'utf8' }).trim(),
  hosted: process.env.GITHUB_ACTIONS === 'true', runner: process.env.RUNNER_NAME ?? null,
  platform: process.platform, node: process.version, origin: origin as SourceOrigin,
  concurrency: 2, total: sources.length, networkSources: sources.filter(s => !s.repositoryPath).length,
  completed: 0, passed: 0, failed: 0, elapsedMs: 0,
  results: [] as SourceAuditResult[],
};
await mkdir(output, { recursive: true });
// Refuse to overwrite evidence from an earlier diagnostic run.
await writeFile(reportPath, `${JSON.stringify(report, null, 2)}\n`, { flag: 'wx' });
let writes = Promise.resolve();
const save = (results: SourceAuditResult[]) => {
  report.results = results;
  report.completed = results.length;
  report.passed = results.filter(r => r.status === 'passed').length;
  report.failed = results.length - report.passed;
  report.elapsedMs = performance.now() - started;
  const body = `${JSON.stringify(report, null, 2)}\n`;
  // Both workers can finish together; serialize writes to the shared report.
  writes = writes.then(async () => {
    await writeFile(`${reportPath}.tmp`, body);
    await rename(`${reportPath}.tmp`, reportPath);
  });
  return writes;
};
console.log(`SOURCE AUDIT start: total=${report.total}; remote=${report.networkSources}; origin=${origin}; report=${reportPath}`);
const results = await auditSources(root, sources, origin, async results => {
  await save(results);
  const last = results.at(-1)!;
  console.log(`SOURCE AUDIT progress: completed=${results.length}/${report.total}; id=${last.id}; status=${last.status}; code=${last.error?.code ?? 'OK'}; elapsed=${(last.elapsedMs / 1000).toFixed(1)}s`);
});
report.status = results.some(r => r.status === 'failed') ? 'failed' : 'passed';
await save(results);
console.log(`SOURCE AUDIT ${report.status}: completed=${report.completed}/${report.total}; passed=${report.passed}; failed=${report.failed}; elapsed=${(report.elapsedMs / 1000).toFixed(1)}s; report=${reportPath}`);
if (process.env.GITHUB_STEP_SUMMARY) {
  const failed = results.filter(r => r.status === 'failed');
  const table = failed.length ? [
    '| Source | Acquisition | Code | Seconds |', '| --- | --- | --- | ---: |',
    ...failed.map(r => `| ${r.id} | ${r.acquisition} | ${r.error?.code ?? 'UNKNOWN'} | ${(r.elapsedMs / 1000).toFixed(1)} |`),
  ].join('\n') : 'All source acquisitions and byte checks passed.';
  await appendFile(process.env.GITHUB_STEP_SUMMARY,
    `## Source download diagnostics\n\nOrigin: **${origin}**. Completed **${report.completed}/${report.total}**; passed **${report.passed}**; failed **${report.failed}**.\n\n${table}\n\nFull URLs, expected/received checksums and exception causes are in the uploaded \`report.json\`; complete stdout/stderr is in \`audit.log\`.\n`);
}
if (report.failed) process.exitCode = 1;
