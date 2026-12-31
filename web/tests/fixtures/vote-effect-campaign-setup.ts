import type { Page } from '@playwright/test';
import { OperationError, restoreOperationError } from '../../src/lib/core/operation-error';
import type {} from './vote-effect-campaign-probe';

/** Small UI/RPC snapshot, including errors raised before the analysis starts. */
export async function voteEffectSetupDiagnostic(page: Page) {
  return page.evaluate(() => ({
    phase: window.__voteEffectCampaign?.phase ?? 'page-loading',
    error: window.__voteEffectCampaign?.error ?? null,
    errorAction: window.__voteEffectCampaign?.errorAction ?? null,
    sourceDisabled: document.querySelector('input[type="file"]')?.matches(':disabled') ?? null,
    sourceErrors: [...document.querySelectorAll('[aria-labelledby="vote-effect-source"] [data-severity="error"]')].map(e => e.textContent),
    status: document.querySelector('[aria-labelledby="vote-effect-status"]')?.textContent ?? null,
  }));
}
/** File upload dispatches change even on disabled inputs. Wait for the page's
 * initialization RPC to finish before invoking its scenario-import handler. */
export async function waitForVoteEffectControl(page: Page, stage: 'initialization' | 'inspection', timeoutMs = 60000) {
  const control = page.getByRole('button', { name: stage === 'initialization' ? 'Usa lo scenario corrente' : 'Avvia analisi', exact: true });
  const expectedPhase = stage === 'initialization' ? 'page-ready' : 'scenario-ready';
  const started = Date.now();
  for (;;) {
    const snapshot = await voteEffectSetupDiagnostic(page);
    if (snapshot.error) throw restoreOperationError(snapshot.error);
    if (snapshot.sourceErrors.length) throw new OperationError('CAMPAIGN_SCENARIO_IMPORT_FAILED', `${snapshot.sourceErrors.join('\n')}\n${snapshot.status ?? ''}`);
    if (snapshot.phase === expectedPhase && snapshot.sourceDisabled === false && await control.count() && await control.isEnabled()) return snapshot;
    if (Date.now() - started >= timeoutMs) throw new OperationError('CAMPAIGN_PAGE_NOT_READY', `Vote-effect ${stage} did not finish: ${JSON.stringify(snapshot)}`);
    await page.waitForTimeout(100);
  }
}
