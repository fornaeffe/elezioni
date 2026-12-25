/** Exhaustive acquisition diagnostics; no source-cache or production writes. */
import { readFile } from 'node:fs/promises';
import { downloadSource, failureCode } from './source-download';
import { sourceMirrorUrl, type SourceOrigin } from './source-mirrors';
import { sha256, sourcePath, verifySource, type Source } from './sources';
import { errorDiagnostic, type ErrorDiagnostic } from '../../src/lib/core/operation-error';

export interface SourceAuditResult {
  id: string;
  path: string;
  upstreamUrl: string;
  acquisition: 'repository' | SourceOrigin;
  location: string;
  expectedBytes: number;
  expectedSha256: string;
  receivedBytes?: number;
  receivedSha256?: string;
  status: 'passed' | 'failed';
  elapsedMs: number;
  error?: ErrorDiagnostic;
}

/** Two workers bound simultaneous downloads and memory. Each source is tested
 * independently, including aliases: a failure never suppresses a later source.
 * Repository originals are read from Git paths, never the downloaded cache. */
export async function auditSources(
  root: string,
  sources: Source[],
  origin: SourceOrigin,
  progress: (results: SourceAuditResult[]) => Promise<void>,
): Promise<SourceAuditResult[]> {
  const results: SourceAuditResult[] = [];
  let next = 0;
  async function worker() {
    while (next < sources.length) {
      const source = sources[next++], started = performance.now();
      const result: SourceAuditResult = {
        id: source.id, path: source.path, upstreamUrl: source.url,
        acquisition: 'upstream', location: source.url,
        expectedBytes: source.bytes, expectedSha256: source.sha256,
        status: 'failed', elapsedMs: 0,
      };
      let stage: 'acquisition' | 'verification' = 'acquisition';
      try {
        if (source.repositoryPath) {
          result.acquisition = 'repository';
          result.location = sourcePath(root, { ...source, path: source.repositoryPath });
        } else {
          const mirror = origin === 'mirror' ? sourceMirrorUrl(source) : undefined;
          result.acquisition = mirror ? 'mirror' : 'upstream';
          result.location = mirror ?? source.url;
        }
        const bytes = result.acquisition === 'repository'
          ? await readFile(result.location)
          : await downloadSource(source, origin);
        result.receivedBytes = bytes.length;
        result.receivedSha256 = sha256(bytes);
        stage = 'verification';
        verifySource(bytes, source);
        result.status = 'passed';
      } catch (error) {
        result.error = errorDiagnostic(error, stage === 'verification' ? 'SOURCE_PIN_MISMATCH' : failureCode(error));
      }
      result.elapsedMs = performance.now() - started;
      results.push(result);
      // Copy the array so asynchronous evidence writes retain a stable snapshot.
      await progress([...results]);
    }
  }
  await Promise.all([worker(), worker()]);
  return results;
}
