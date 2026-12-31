import { defineConfig } from '@playwright/test';
import { voteEffectCampaignFiles, voteEffectCampaignSettings } from './scripts/acceptance/vote-effect-campaign';
const directory = process.env.VE_RESOURCE_RUN_DIR;
if (!directory) throw new Error('Launch through npm run benchmark:vote-effect (or benchmark:vote-effect:smoke)');
const files = voteEffectCampaignFiles(directory), settings = voteEffectCampaignSettings();
export default defineConfig({ testDir: 'tests/benchmarks', testMatch: 'vote-effect-resources.spec.ts',
  workers: 1, fullyParallel: false, retries: 0, timeout: settings.timeoutMs + 120000,
  reporter: [['./scripts/acceptance/compact-reporter.ts', { log: files.log, report: files.tests }], ['json', { outputFile: files.tests }]],
  outputDir: `${directory}/artifacts`, use: { trace: 'off', screenshot: 'off' },
  webServer: { command: 'node --import tsx tests/fixtures/serve-static-release.ts',
    env: { BASE_PATH: settings.base, ACCEPTANCE_SERVER_PORT: String(settings.port) },
    url: `http://127.0.0.1:${settings.port}${settings.base}/`, reuseExistingServer: false, timeout: 30000, stdout: 'pipe', stderr: 'pipe' } });
