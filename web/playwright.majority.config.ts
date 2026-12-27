import { defineConfig, devices } from '@playwright/test';
export default defineConfig({ testDir: 'tests/e2e', testMatch: 'majority-composer.spec.ts', workers: 1, retries: 0,
    reporter: 'list', use: { ...devices['Desktop Chrome'], baseURL: 'http://127.0.0.1:4179', trace: 'retain-on-failure' },
    webServer: { command: 'npm run dev -- --host 127.0.0.1 --port 4179', url: 'http://127.0.0.1:4179', reuseExistingServer: !process.env.CI } });
