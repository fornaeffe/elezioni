/** Reviewed repository JSON must have identical bytes in every checkout. */
import { readFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { OperationError } from '../../src/lib/core/operation-error';

export const REVIEWED_INPUT_PATHS = [
  'data/source-manifest.json',
  'data/reform-model-source-manifest.json',
  'data/fast-share-source-manifest.json',
  'data/sources/polls/history/elections-manifest.json',
  'data/sources/polls/archive.json',
  'data/sources/polls/entities.json',
  'data/sources/polls/manifest.json',
  'data/sources/fast-share/poll-refinements.json',
] as const;

/** Preserve byte provenance: reject incompatible newlines rather than silently
 * normalizing input bytes while hashing them. Original remote sources use their
 * separate size/SHA-256 contract and must never pass through this reader. */
export async function readReviewedJson(path: string): Promise<Buffer> {
  const bytes = await readFile(path);
  if (bytes.includes(13)) throw new OperationError('REVIEWED_JSON_LINE_ENDINGS',
    `Reviewed JSON requires LF line endings: ${path}. Convert the working file from CRLF/CR to LF before preparing or reviewing dependency pins.`);
  return bytes;
}

export async function readReviewedInputs(root: string) {
  return Object.fromEntries(await Promise.all(REVIEWED_INPUT_PATHS.map(async path => [
    path, JSON.parse((await readReviewedJson(resolve(root, path))).toString('utf8')),
  ])));
}
