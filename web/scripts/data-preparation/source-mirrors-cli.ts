/** Verify release assets independently of downloaded caches and generated data. */
import { readFile } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';
import { resolve } from 'node:path';
import { downloadSource } from './source-download';
import { mirroredSources, sourceMirrorUrl } from './source-mirrors';
import { readSource, verifySource, type SourceManifest } from './sources';

const root = fileURLToPath(new URL('../../../', import.meta.url));
const [mode, ...extra] = process.argv.slice(2);
if (!['local', 'remote'].includes(mode) || extra.length)
  throw new Error('Use npm run data:mirror -- local|remote');
const manifest: SourceManifest = JSON.parse(await readFile(resolve(root, 'data/source-manifest.json'), 'utf8'));
const sources = mirroredSources(manifest.sources);
let total = 0;
for (const source of sources) {
  const bytes = mode === 'local'
    ? await readSource(resolve(root, 'data/sources'), source)
    : await downloadSource(source, 'mirror');
  verifySource(bytes, source);
  total += bytes.length;
  console.log(JSON.stringify({ id: source.id, path: source.path, bytes: bytes.length,
    sha256: source.sha256, mirror: sourceMirrorUrl(source), status: 'verified' }));
}
console.log(JSON.stringify({ status: 'passed', mode, sources: sources.length, bytes: total }));
