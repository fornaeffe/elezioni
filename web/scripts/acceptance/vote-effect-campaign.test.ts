import { expect, it } from 'vitest';
import { timingDistribution, VoteEffectCampaignEvidence, voteEffectBaselineScenario, voteEffectCampaignEvents, voteEffectCampaignFiles,
  voteEffectCampaignSettings } from './vote-effect-campaign';
import { voteEffectPageFixture } from '../../tests/fixtures/vote-effect-page-input';
import type { VoteEffectCommitEvidence } from '../../src/lib/politics/vote-effect/session';

it('keeps one full baseline at 1000 IDs/four workers and gives smoke a distinct explicit scope', () => {
  expect(voteEffectCampaignSettings({})).toMatchObject({ smoke: false, simulations: 1000, workers: 4, timeoutMs: 12 * 3600000 });
  expect(voteEffectCampaignSettings({ VE_RESOURCE_SMOKE: '1' })).toMatchObject({ smoke: true, simulations: 2, workers: 1 });
  expect(voteEffectCampaignSettings({ VE_RESOURCE_PREFLIGHT: '1' })).toMatchObject({ smoke: false, preflight: true, simulations: 1000, workers: 4, timeoutMs: 120000 });
  expect(() => voteEffectCampaignSettings({ VE_RESOURCE_SMOKE: '1', VE_RESOURCE_PREFLIGHT: '1' })).toThrow();
  expect(() => voteEffectCampaignSettings({ VE_RESOURCE_TIMEOUT_HOURS: 'NaN' })).toThrow();
  expect(() => voteEffectCampaignSettings({ VE_RESOURCE_TIMEOUT_HOURS: '0' })).toThrow();
  expect(voteEffectCampaignFiles('.').summary).toMatch(/campaign.summary.json$/);
});
it('retains authored input/seeds and changes only run size and worker policy', async () => {
  const { scenario } = await voteEffectPageFixture(), before = structuredClone(scenario);
  const baseline = voteEffectBaselineScenario(scenario);
  expect({ ...baseline, execution: scenario.execution }).toEqual(scenario);
  expect(baseline.execution).toEqual({ ...scenario.execution, simulations: 1000, workers: { kind: 'fixed', count: 4 } });
  expect(scenario).toEqual(before);
  expect(() => voteEffectBaselineScenario({ ...scenario, renewal: 'camera' })).toThrow(/joint/);
});
it('computes distributions without inventing measurements for missing data', () => {
  expect(timingDistribution([])).toBeNull();
  expect(timingDistribution([30, 0, 10, 20])).toEqual({ count: 4, sumMs: 60, minMs: 0, medianMs: 15, p95Ms: 30, maxMs: 30 });
  expect(() => timingDistribution([NaN])).toThrow();
});
it('retains failed membership and per-list work separately from evidence counts and old-format omissions', () => {
  const rows = new VoteEffectCampaignEvidence();
  const row: VoteEffectCommitEvidence = { simulation: 1, phase: 'analysis', previousHash: '', sha256: 'x',
    timings: { generationMs: 2, baseMs: 3, alternativesMs: 6, projectionMs: 1 },
    diagnostics: [{ stage: 'alternative', listId: 'a', error: { code: 'LEGAL_ERROR', message: 'Preserved reason' } }],
    work: { votesMs: 1, assemblyMs: 1, ballotCountsMs: 0, baseScrutinyMs: 3,
      alternatives: [{ listId: 'a', perturbationMs: 2, scrutinyMs: 4, scrutinyCalls: 1 }] } };
  rows.add(row); rows.add({ ...row, simulation: 2, work: undefined, diagnostics: [] });
  expect(rows.ids.analysis).toEqual([1, 2]); expect(rows.diagnostics).toMatchObject([{ simulation: 1, listId: 'a', errors: 1 }]);
  const summary = rows.summary(); expect(summary.errorGroups).toBe(1);
  expect(summary.workerTime['analysis.list:a.scrutinyMs']).toMatchObject({ count: 1, sumMs: 4 });
  expect(summary.workerTime['analysis.votesMs']?.count).toBe(1);
  expect(() => rows.add({ ...row, simulation: 4 })).toThrow(/Non-contiguous/);
});
it('keeps four useful events and all unknown coverage in the exported event cells', async () => {
  const { view } = await voteEffectPageFixture(), a = voteEffectCampaignEvents(view).find(a => a.listId === 'a')!;
  expect(a.cells.some(c => c.positive === 4)).toBe(true);
  const { view: partial } = await voteEffectPageFixture(5, 1);
  expect(voteEffectCampaignEvents(partial).some(a => a.cells.some(c => c.positiveUnknown === 4))).toBe(true);
});
