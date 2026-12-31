import { defineConfig, devices } from '@playwright/test';
const base = process.env.BASE_PATH ?? '', prebuilt = process.env.VE04_PREBUILT === '1';
export default defineConfig({ testDir: 'tests/e2e', testMatch: 'vote-effect-page.spec.ts', workers: 1, retries: 0,
  expect: { timeout: 30000 },
  reporter: [['list'], ['json', { outputFile: `../data/derived/vote-effect-ve04/browser${base ? '.base' : ''}${prebuilt ? '.static' : ''}.summary.json` }]],
  outputDir: `../data/derived/vote-effect-ve04/browser${base ? '.base' : ''}${prebuilt ? '.static' : ''}-artifacts`,
  use: { ...devices['Desktop Chrome'], channel: process.env.PLAYWRIGHT_CHANNEL, baseURL: 'http://127.0.0.1:4191', trace: 'retain-on-failure', screenshot: 'only-on-failure' },
  webServer: { command: prebuilt ? 'node --import tsx tests/fixtures/serve-static-release.ts' : 'npm run dev -- --host 127.0.0.1 --port 4191',
    env: { ACCEPTANCE_SERVER_PORT: '4191' }, url: `http://127.0.0.1:4191${base}/`, reuseExistingServer: false, timeout: 120000 } });
