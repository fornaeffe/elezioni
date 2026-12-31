import { expect, it } from 'vitest';
import { voteEffectPageFixture } from '../../../../tests/fixtures/vote-effect-page-input';
import { formatVoteEffectBounds, voteEffectResultTables, voteEffectRows, voteEffectUtilityRows } from './result-tables';
import { resultTablesToCsv } from '../../core/result-export';

it('presents four events, preserves requested N and derives per-vote national utility with separate chamber components', async () => {
  const { view } = await voteEffectPageFixture();
  const rows = voteEffectRows(view, 'a', 'national:total'), a = rows.find(r => r.unit.id === 'list:a')!;
  expect(a.positive).toMatchObject({ events: 4, lower: 0.8, upper: 0.8 });
  expect(a.mean).toEqual({ lower: 1.6, upper: 1.6 }); expect(a.perVote).toEqual({ lower: 0.16, upper: 0.16 });
  const weights = { 'list:a': 2, 'list:b': -1 }, score = voteEffectUtilityRows(view, weights)[0];
  expect(score.score.lower).toBeCloseTo(480000); score.components.forEach(c => expect(c.score.lower).toBeCloseTo(240000));
  const csv = resultTablesToCsv(voteEffectResultTables(view, weights));
  expect(csv).toContain('480000'); expect(csv).toContain('Coppie esatte');
  expect(formatVoteEffectBounds(a.positive, true)).toMatch(/^80\s*%$/);
});
it('keeps negative-weight bounds and missing coverage instead of presenting a partial exact mean', async () => {
  const { view } = await voteEffectPageFixture(5, 1);
  const row = voteEffectRows(view, 'a', 'national:total').find(r => r.unit.id === 'list:a')!;
  expect(row.exactPairs).toBe(1); expect(row.positive.unknown).toBe(4); expect(row.mean.lower).toBeLessThan(0);
  const positive = voteEffectUtilityRows(view, { 'list:a': 1 })[0].score, negative = voteEffectUtilityRows(view, { 'list:a': -1 })[0].score;
  expect(negative).toEqual({ lower: -positive.upper, upper: -positive.lower });
});
