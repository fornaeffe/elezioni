import { test, expect, type BrowserContext } from '@playwright/test';
import authored from '../../../data/politics-default-scenario.json' with { type: 'json' };
import { installVoteEffectCampaignProbe } from '../fixtures/vote-effect-campaign-probe';
import { waitForVoteEffectControl, voteEffectSetupDiagnostic } from '../fixtures/vote-effect-campaign-setup';
import { voteEffectBaselineScenario } from '../../scripts/acceptance/vote-effect-campaign';

const scenario = voteEffectBaselineScenario(authored), url = '/elezioni/politics/vote-effect/';
const file = { name: 'scenario.json', mimeType: 'application/json', buffer: Buffer.from(JSON.stringify(scenario)) };
async function initialIndex(context: BrowserContext, behavior: 'delay' | 'failure') {
  // Fault injection stays in the test transport: the real static worker and
  // real national scenario/assets still perform inspection, never fitting.
  await context.route(/\/vote-effect\.worker-[^/]+\.js$/, async route => {
    const response = await route.fetch();
    const prefix = behavior === 'failure'
      ? `IDBFactory.prototype.open = function(){throw new DOMException('Injected IndexedDB failure','QuotaExceededError');};`
      : `const originalOpen = IDBFactory.prototype.open;
        IDBFactory.prototype.open = function(...args) {
          const request = originalOpen.apply(this,args), setter = Object.getOwnPropertyDescriptor(IDBRequest.prototype,'onsuccess').set;
          Object.defineProperty(request,'onsuccess',{set(callback){setter.call(request,function(event){setTimeout(()=>callback.call(request,event),1000);});}});
          return request; };`;
    await route.fulfill({ response, body: prefix + await response.text() });
  });
}
test.beforeEach(async ({ context }) => context.addInitScript(installVoteEffectCampaignProbe));

test('waits for the initial IndexedDB index before importing the real default scenario', async ({ context, page }) => {
  await initialIndex(context, 'delay'); await page.goto(url);
  const ready = await waitForVoteEffectControl(page, 'initialization'); expect(ready.sourceDisabled).toBe(false);
  await page.getByLabel('Importa scenario politico', { exact: true }).setInputFiles(file);
  await waitForVoteEffectControl(page, 'inspection');
  await expect(page.getByRole('button', { name: 'Avvia analisi', exact: true })).toBeEnabled();
  const probe = await page.evaluate(() => { const { request, result, ...p } = window.__voteEffectCampaign; return p; });
  expect(probe.error).toBeNull(); expect(probe.phase).toBe('scenario-ready'); expect(probe.preparation).toBeNull(); expect(probe.id).toBeNull();
  expect(await page.getByLabel('Collegio Camera', { exact: true }).locator('option').allTextContents()).toContain('Emilia-Romagna - P01 · camera:P:080001');
});

test('fails immediately with the original storage diagnostic when initial index loading fails', async ({ context, page }) => {
  await initialIndex(context, 'failure'); await page.goto(url);
  await expect(waitForVoteEffectControl(page, 'initialization', 5000)).rejects.toMatchObject({ code: 'VOTE_EFFECT_STORAGE_QUOTA' });
  const diagnostic = await voteEffectSetupDiagnostic(page);
  expect(diagnostic.errorAction).toBe('index'); expect(diagnostic.error?.cause?.message).toContain('Injected IndexedDB failure');
});

test('keeps the original inspect error for a missing national asset instead of timing out on the button', async ({ context, page }) => {
  await context.route(`**/${scenario.data.historical.uri}`, r => r.fulfill({ status: 404, body: 'Missing pinned asset' }));
  await page.goto(url); await waitForVoteEffectControl(page, 'initialization');
  await page.getByLabel('Importa scenario politico', { exact: true }).setInputFiles(file);
  await expect(waitForVoteEffectControl(page, 'inspection', 5000)).rejects.toMatchObject({ code: 'VOTE_EFFECT_MISSING_ASSET' });
  const diagnostic = await voteEffectSetupDiagnostic(page);
  expect(diagnostic.errorAction).toBe('inspect'); expect(diagnostic.error?.message).toContain('historical (404)');
});

test('reports file parsing errors even when no inspect RPC can be sent', async ({ page }) => {
  await page.goto(url); await waitForVoteEffectControl(page, 'initialization');
  await page.getByLabel('Importa scenario politico', { exact: true }).setInputFiles({ ...file, buffer: Buffer.from('{broken') });
  await expect(waitForVoteEffectControl(page, 'inspection', 5000)).rejects.toMatchObject({ code: 'CAMPAIGN_SCENARIO_IMPORT_FAILED' });
  const diagnostic = await voteEffectSetupDiagnostic(page);
  expect(diagnostic.sourceErrors.length).toBeGreaterThan(0); expect(diagnostic.error).toBeNull();
});
