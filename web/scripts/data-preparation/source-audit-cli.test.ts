import { afterEach, expect, it, vi } from 'vitest';
import { mkdtemp, readFile, readdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { basename, join, relative } from 'node:path';
import { sha256 } from './sources';

const { workspaceSources, downloadSource } = vi.hoisted(() => ({
  workspaceSources: vi.fn(), downloadSource: vi.fn(),
}));
vi.mock('./workspace-history', () => ({ workspaceSources }));
vi.mock('./source-download', async importOriginal => ({
  ...await importOriginal<typeof import('./source-download')>(), downloadSource,
}));

const originalArgs = [...process.argv], originalExitCode = process.exitCode;
let output: string | undefined;
afterEach(async () => {
  process.argv = originalArgs; process.exitCode = originalExitCode;
  vi.restoreAllMocks(); vi.unstubAllEnvs();
  if (output) {
    if (!basename(output).startsWith('elezioni-source-audit-cli-') || relative(tmpdir(), output).startsWith('..'))
      throw new Error('Unsafe CLI audit cleanup');
    await rm(output, { recursive: true, force: true });
  }
});

it('persists a complete failed report and GitHub summary after testing all sources', async () => {
  output = await mkdtemp(join(tmpdir(), 'elezioni-source-audit-cli-'));
  const summary = join(output, 'summary.md'), bytes = Buffer.from('reviewed original');
  vi.stubEnv('GITHUB_STEP_SUMMARY', summary);
  vi.spyOn(console, 'log').mockImplementation(() => {});
  workspaceSources.mockResolvedValue(['valid', 'timeout', 'changed'].map(id => ({
    id, path: `${id}.bin`, url: `https://example.invalid/${id}`, headers: {}, bytes: bytes.length, sha256: sha256(bytes),
  })));
  downloadSource.mockImplementation(async (source: { id: string }) => {
    if (source.id === 'timeout') throw Object.assign(new Error('unreachable'), { code: 'ETIMEDOUT' });
    return source.id === 'changed' ? Buffer.from('changed') : bytes;
  });
  process.argv = ['node', 'source-audit-cli.ts', '--origin', 'upstream', '--output', output];
  await import('./source-audit-cli');
  expect(process.exitCode).toBe(1);
  expect(downloadSource).toHaveBeenCalledTimes(3);
  const report = JSON.parse(await readFile(join(output, 'report.json'), 'utf8'));
  expect(report).toMatchObject({ status: 'failed', origin: 'upstream', total: 3, completed: 3, passed: 1, failed: 2 });
  expect(report.results).toHaveLength(3);
  expect(report.results.find((r: { id: string }) => r.id === 'timeout').error.code).toBe('ETIMEDOUT');
  const markdown = await readFile(summary, 'utf8');
  expect(markdown).toContain('Completed **3/3**');
  expect(markdown).toContain('| timeout | upstream | ETIMEDOUT |');
  expect(markdown).toContain('| changed | upstream | SOURCE_PIN_MISMATCH |');
  expect(await readdir(output)).toEqual(['report.json', 'summary.md']);
});
