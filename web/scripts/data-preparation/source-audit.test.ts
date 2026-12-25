import { afterEach, describe, expect, it, vi } from 'vitest';
import { mkdtemp, mkdir, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { basename, join, relative } from 'node:path';
import * as transport from './source-download';
import { auditSources, type SourceAuditResult } from './source-audit';
import { sha256, type Source } from './sources';

const bytes = Buffer.from('reviewed original');
const entry = (id: string): Source => ({ id, path: `${id}.bin`, url: `https://example.invalid/${id}`,
  headers: {}, bytes: bytes.length, sha256: sha256(bytes) });
const directories: string[] = [];
async function directory() {
  const d = await mkdtemp(join(tmpdir(), 'elezioni-source-audit-'));
  directories.push(d); return d;
}
afterEach(async () => {
  vi.restoreAllMocks();
  for (const d of directories.splice(0)) {
    if (!basename(d).startsWith('elezioni-source-audit-') || relative(tmpdir(), d).startsWith('..'))
      throw new Error('Unsafe audit cleanup');
    await rm(d, { recursive: true, force: true });
  }
});

describe('complete production source diagnostics', () => {
  it('records transport and checksum failures and still checks every later source', async () => {
    const root = await directory(), progress = vi.fn(async (_results: SourceAuditResult[]) => {});
    const cause = Object.assign(new Error('connection stalled'), { code: 'UND_ERR_CONNECT_TIMEOUT' });
    const download = vi.spyOn(transport, 'downloadSource').mockImplementation(async source => {
      if (source.id === 'timeout') throw new TypeError('fetch failed', { cause });
      if (source.id === 'changed') return Buffer.from('upstream drift');
      return bytes;
    });
    const results = await auditSources(root, ['timeout', 'changed', 'valid'].map(entry), 'upstream', progress);
    expect(results).toHaveLength(3); expect(download).toHaveBeenCalledTimes(3);
    expect(progress).toHaveBeenCalledTimes(3);
    expect(progress.mock.calls.map(call => call[0].length)).toEqual([1, 2, 3]);
    const timeout = results.find(r => r.id === 'timeout')!;
    expect(timeout.error).toMatchObject({ code: 'UND_ERR_CONNECT_TIMEOUT', name: 'TypeError',
      message: 'fetch failed', cause: { message: 'connection stalled' } });
    expect(timeout.error?.stack).toContain('TypeError: fetch failed');
    expect(results.find(r => r.id === 'changed')).toMatchObject({ status: 'failed',
      receivedSha256: sha256(Buffer.from('upstream drift')), error: { code: 'SOURCE_PIN_MISMATCH' } });
    expect(results.find(r => r.id === 'valid')).toMatchObject({ status: 'passed', receivedSha256: sha256(bytes) });
  });

  it('bypasses a valid downloaded cache when diagnosing a remote source', async () => {
    const root = await directory(), source = entry('cached');
    await mkdir(join(root, 'data/sources'), { recursive: true });
    await writeFile(join(root, 'data/sources', source.path), bytes);
    const download = vi.spyOn(transport, 'downloadSource').mockRejectedValue(Object.assign(new Error('offline'), { code: 'ENETUNREACH' }));
    const results = await auditSources(root, [source], 'upstream', async () => {});
    expect(download).toHaveBeenCalledOnce();
    expect(results[0]).toMatchObject({ status: 'failed', acquisition: 'upstream', error: { code: 'ENETUNREACH' } });
  });

  it('verifies repository snapshots directly and reports missing ones without network fallback', async () => {
    const root = await directory();
    await writeFile(join(root, 'snapshot.bin'), bytes);
    const download = vi.spyOn(transport, 'downloadSource');
    const results = await auditSources(root, [
      { ...entry('local'), repositoryPath: 'snapshot.bin' },
      { ...entry('missing'), repositoryPath: 'absent.bin' },
    ], 'mirror', async () => {});
    expect(download).not.toHaveBeenCalled();
    expect(results.find(r => r.id === 'local')).toMatchObject({ acquisition: 'repository', status: 'passed' });
    expect(results.find(r => r.id === 'missing')).toMatchObject({ acquisition: 'repository',
      status: 'failed', error: { code: 'ENOENT' } });
  });

  it('reports the effective deployment URL and passes the selected origin to the shared downloader', async () => {
    const root = await directory(), source = { ...entry('bolzano-annex-4'), path: 'bolzano-annex-4.html' };
    const download = vi.spyOn(transport, 'downloadSource').mockResolvedValue(bytes);
    const results = await auditSources(root, [source, entry('other')], 'mirror', async () => {});
    expect(download).toHaveBeenCalledWith(source, 'mirror');
    expect(results.find(r => r.id === source.id)).toMatchObject({ acquisition: 'mirror',
      location: 'https://github.com/fornaeffe/elezioni/releases/download/sources-geography-2022-v2/bolzano-annex-4.html' });
    expect(results.find(r => r.id === 'other')).toMatchObject({ acquisition: 'upstream', location: entry('other').url });
  });

  it('bounds concurrent downloads to two while retaining every source result', async () => {
    const root = await directory();
    let active = 0, maximum = 0;
    vi.spyOn(transport, 'downloadSource').mockImplementation(async () => {
      active++; maximum = Math.max(maximum, active);
      await new Promise<void>(resolve => setImmediate(resolve));
      active--; return bytes;
    });
    const sources = ['one', 'two', 'three', 'four', 'five'].map(entry);
    const results = await auditSources(root, sources, 'upstream', async () => {});
    expect(maximum).toBe(2);
    expect(results.map(r => r.id).sort()).toEqual(sources.map(s => s.id).sort());
    expect(results.every(r => r.status === 'passed')).toBe(true);
  });
});
