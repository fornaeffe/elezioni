import { defineConfig, devices } from '@playwright/test';
const base = process.env.BASE_PATH ?? '';
export default defineConfig({ testDir: 'tests/e2e', testMatch: 'vote-effect-runtime.spec.ts', workers: 1, retries: 0,
  reporter: [['list'], ['json', { outputFile: process.env.VOTE_EFFECT_BROWSER_REPORT ?? `../data/derived/vote-effect-ve03/browser${base ? '.base' : ''}.summary.json` }]],
  outputDir: '../data/derived/vote-effect-ve03/browser-artifacts',
  use: { ...devices['Desktop Chrome'], channel: process.env.PLAYWRIGHT_CHANNEL, baseURL: 'http://127.0.0.1:4187', trace: 'off' },
  webServer: { command: 'npm run dev -- --host 127.0.0.1 --port 4187', url: `http://127.0.0.1:4187${base}/`, reuseExistingServer: false } });
