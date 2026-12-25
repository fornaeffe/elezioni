import { afterEach, describe, expect, it } from 'vitest';
import { mkdir, mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import { dirname, basename, join, relative } from 'node:path';
import { tmpdir } from 'node:os';
import { readReviewedInputs, readReviewedJson, REVIEWED_INPUT_PATHS } from './reviewed-inputs';
import { releaseInputs } from './fast-share-release-inputs';
import { prepareSharePolls } from './fast-share-polls';
import { prepareSelectedPolls } from './polls';
import { sha256 } from './sources';

const directories: string[] = [];
async function directory() {
  const root = await mkdtemp(join(tmpdir(), 'elezioni-reviewed-json-'));
  directories.push(root); return root;
}
async function put(root: string, path: string, bytes: string) {
  const file = join(root, path);
  await mkdir(dirname(file), { recursive: true }); await writeFile(file, bytes);
  return file;
}
afterEach(async () => {
  for (const root of directories.splice(0)) {
    if (!basename(root).startsWith('elezioni-reviewed-json-') || relative(tmpdir(), root).startsWith('..'))
      throw new Error('Unsafe reviewed-input cleanup');
    await rm(root, { recursive: true, force: true });
  }
});

describe('reviewed JSON checkout contract', () => {
  it('retains exact LF bytes and their provenance hash', async () => {
    const root = await directory(), content = '{\n  "label": "città"\n}\n';
    const path = await put(root, 'input.json', content), bytes = await readReviewedJson(path);
    expect(bytes.equals(Buffer.from(content))).toBe(true);
    expect(sha256(bytes)).toBe(sha256(Buffer.from(content)));
  });
  it.each(['\r\n', '\r'])('rejects %j without silently normalizing or rewriting the file', async newline => {
    const root = await directory(), content = ['{', '  "value": 1', '}', ''].join(newline);
    const path = await put(root, 'input.json', content);
    await expect(readReviewedJson(path)).rejects.toMatchObject({ code: 'REVIEWED_JSON_LINE_ENDINGS' });
    await expect(readReviewedJson(path)).rejects.toThrow('Convert the working file');
    expect((await readFile(path)).equals(Buffer.from(content))).toBe(true);
  });
  it('allows an escaped carriage return inside a JSON string', async () => {
    const root = await directory(), content = '{"value":"\\r\\n"}\n';
    const path = await put(root, 'input.json', content);
    expect(JSON.parse((await readReviewedJson(path)).toString())).toEqual({ value: '\r\n' });
  });
  it('checks reviewed bytes before loading production sources or caches', async () => {
    const root = await directory();
    for (const path of REVIEWED_INPUT_PATHS) await put(root, path, '{}\n');
    const path = 'data/sources/fast-share/poll-refinements.json';
    await put(root, path, '{}\r\n');
    await expect(readReviewedInputs(root)).rejects.toMatchObject({ code: 'REVIEWED_JSON_LINE_ENDINGS' });
    // No original source/cache files exist: the checkout error must precede them.
    await expect(releaseInputs(root, join(root, 'absent-sources'), join(root, 'absent-cache')))
      .rejects.toMatchObject({ code: 'REVIEWED_JSON_LINE_ENDINGS' });
    await put(root, path, '{}\n');
    expect(Object.keys(await readReviewedInputs(root))).toEqual([...REVIEWED_INPUT_PATHS]);
  });
  it('rejects CRLF refinements at the direct poll-preparation entry point', async () => {
    const root = await directory();
    await put(root, 'data/sources/fast-share/poll-refinements.json', '{"questions":[]}\r\n');
    await expect(prepareSharePolls(root)).rejects.toMatchObject({ code: 'REVIEWED_JSON_LINE_ENDINGS' });
  });
  it('rejects CRLF archive bytes before calculating poll observation identities', async () => {
    const root = await directory();
    for (const path of ['manifest.json', 'archive.json', 'entities.json']) await put(root, path, '{}\n');
    await put(root, 'archive.json', '{}\r\n');
    await expect(prepareSelectedPolls(root, root)).rejects.toMatchObject({ code: 'REVIEWED_JSON_LINE_ENDINGS' });
  });
});
