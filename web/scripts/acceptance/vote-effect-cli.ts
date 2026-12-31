import { spawn, execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { runLoggedCommand } from './logged-command';
import { requireBrowserAcceptance } from './reports';
import { voteEffectCampaignFiles } from './vote-effect-campaign';

const smoke = process.argv.slice(2).includes('--smoke');
const preflight = process.argv.slice(2).includes('--preflight');
if (smoke && preflight || process.argv.slice(2).some(a => !['--smoke', '--preflight'].includes(a))) throw new Error('Select --smoke, --preflight or the full reform/M02 baseline');
const web = fileURLToPath(new URL('../../', import.meta.url));
const root = resolve(web, process.env.VE_RESOURCE_OUTPUT ?? '../data/derived/vote-effect-resources');
const directory = resolve(root, `${smoke ? 'smoke' : preflight ? 'preflight' : 'baseline'}-${new Date().toISOString().replace(/[:.]/g, '-')}-${process.pid}`);
await mkdir(root, { recursive: true });
await mkdir(directory, { recursive: false });
const files = voteEffectCampaignFiles(directory);
const execute = promisify(execFile);
const revision = await execute('git', ['rev-parse', 'HEAD'], { cwd: web, windowsHide: true });
const dirty = await execute('git', ['status', '--porcelain'], { cwd: web, windowsHide: true });
const initial = { schemaVersion: 1, status: 'preparing', smoke, preflight, directory,
  git: { revision: revision.stdout.trim(), changes: dirty.stdout.trim().split(/\r?\n/).filter(Boolean) }, ...files };
// Persist the index before build/browser startup, including setup failures.
await writeFile(files.summary, JSON.stringify(initial, null, 2) + '\n');
console.log(`[campaign] ${smoke ? 'constructed smoke' : preflight ? 'production scenario preflight, no fitting or simulations' : 'reform/M02 baseline, 1000 IDs, four workers'}; summary=${files.summary}`);
try {
  const npm = process.env.npm_execpath; if (!npm) throw new Error('Launch through npm run benchmark:vote-effect');
  const environment = { ...process.env, BASE_PATH: '/elezioni', VE_RESOURCE_SMOKE: smoke ? '1' : '0', VE_RESOURCE_PREFLIGHT: preflight ? '1' : '0', VE_RESOURCE_RUN_DIR: directory };
  const built = await runLoggedCommand({ name: 'vote-effect static build', command: process.execPath,
    args: [npm, 'run', 'build'], cwd: web, log: files.buildLog, env: environment });
  if (built.status !== 'passed') throw new Error(`Build failed: ${files.buildLog}`);
  await writeFile(files.summary, JSON.stringify({ ...initial, build: built }, null, 2) + '\n');
  const code = await new Promise<number | null>((done, reject) => {
    const child = spawn(process.execPath, [fileURLToPath(new URL('../../node_modules/@playwright/test/cli.js', import.meta.url)),
      'test', '--config', 'playwright.vote-effect-resources.config.ts'], { cwd: web, env: environment, windowsHide: true, stdio: 'inherit' });
    child.on('error', reject); child.on('close', done);
  });
  if (code !== 0) throw new Error(`Campaign runner exit: ${code}; ${files.tests}`);
  requireBrowserAcceptance(JSON.parse(await readFile(files.tests, 'utf8')));
} catch (error) {
  const saved = JSON.parse(await readFile(files.summary, 'utf8').catch(() => JSON.stringify(initial)));
  await writeFile(files.summary, JSON.stringify({ ...saved, status: 'failed', runnerError: error instanceof Error ? error.message : String(error) }, null, 2) + '\n');
  console.error(`[campaign] failed; summary=${files.summary}`); process.exitCode = 1;
}
