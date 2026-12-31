import { defineConfig } from '@playwright/test';
import { resolve } from 'node:path';
const directory = resolve('../data/derived/vote-effect-setup-fix');
export default defineConfig({ testDir: 'tests/benchmarks', testMatch: 'vote-effect-setup.spec.ts', workers: 1,
  retries: 0, timeout: 20000,
  reporter: [['./scripts/acceptance/compact-reporter.ts', { log: `${directory}/setup.log`, report: `${directory}/setup.summary.json` }],
    ['json', { outputFile: `${directory}/setup.summary.json` }]],
  outputDir: `${directory}/artifacts`, use: { channel: 'chrome', baseURL: 'http://127.0.0.1:4195' },
  webServer: { command: 'npm run build && node --import tsx tests/fixtures/serve-static-release.ts',
    env: { BASE_PATH: '/elezioni', ACCEPTANCE_SERVER_PORT: '4195' }, url: 'http://127.0.0.1:4195/elezioni/',
    reuseExistingServer: false, timeout: 120000, stdout: 'pipe', stderr: 'pipe' } });
