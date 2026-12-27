import { describe, expect, it } from 'vitest';
import { fileURLToPath } from 'node:url';
import { implementationSources } from './fast-share-release-io';

const root = fileURLToPath(new URL('../../../', import.meta.url));

// Use the release fingerprint's actual traversal, including type dependencies.
// Scenario presentation metadata remains part of legacy scenario validation and
// adaptation; result presentation, application protocols and I/O must stay out.
const applicationDependency = /(?:\/workers\/|\/results\/|\/ui\/|\.svelte(?:\.ts)?$|\/(?:result-store|statistics-cache|result-export|result-record-types|result-storage-types|simulation-result|simulation-protocol|result-table|result-service[^/]*|archive-[^/]*|stored-[^/]*|result-presentation|result-series|election-probability)\.ts$)/;

describe('generation and scrutiny dependency boundaries', () => {
  it.each([
    'web/src/lib/politics/reform-2026/vote-share/unified-generation.ts',
    'web/src/lib/politics/generation/m02.ts',
    'web/src/lib/politics/reform-2026/scrutiny.ts',
  ])('%s does not depend on application results, persistence or workers', async (entry) => {
    const sources = await implementationSources(root, entry);
    expect(Object.keys(sources).filter(path => applicationDependency.test(path))).toEqual([]);
  });

  it.each([
    'election-types', 'scenario-types', 'list-kind', 'diagnostics',
    'result-table', 'simulation-result', 'simulation-protocol',
    'result-storage-types', 'result-record-types', 'export-scenario',
  ])('the %s contract does not reach application I/O implementations', async (name) => {
    const sources = await implementationSources(root, `web/src/lib/core/${name}.ts`);
    expect(Object.keys(sources).filter(path =>
      /(?:\/workers\/|\/results\/|\/ui\/|\/(?:result-store|statistics-cache|result-export|archive-[^/]*)\.ts$)/.test(path),
    )).toEqual([]);
  });
});
