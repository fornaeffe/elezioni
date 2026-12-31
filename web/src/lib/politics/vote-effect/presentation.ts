import { voteEffectError } from './contract';
import type { VoteEffectBounds, VoteEffectResultLayout, VoteEffectStatistics } from './types';
import { requireVoteEffectIncrement } from './planning';

/** Finite-interval seat effect, never probability / h. */
export function voteEffectPerVote(mean: VoteEffectBounds, increment: number): VoteEffectBounds {
  requireVoteEffectIncrement(increment);
  if (!Number.isFinite(mean.lower) || !Number.isFinite(mean.upper) || mean.lower > mean.upper)
    voteEffectError('INVALID_SAMPLE', 'Invalid mean-seat interval');
  return { lower: mean.lower / increment, upper: mean.upper / increment };
}

/** Preserve catalogue order: overlapping score intervals are not a certified
 * ranking. No score, including one based on four events, is filtered out. */
export function voteEffectScores(layout: VoteEffectResultLayout, statistics: VoteEffectStatistics, weights: Readonly<Record<string, number>>, scopeId = 'national:total') {
  if (statistics.layoutKey !== layout.key || statistics.requested !== layout.requested ||
    statistics.alternatives.some(a => a.measures.length !== layout.cells.length))
    voteEffectError('INVALID_SAMPLE', 'Score statistics belong to another layout or have missing cells');
  requireVoteEffectIncrement(statistics.increment);
  for (const [id, weight] of Object.entries(weights)) {
    if (!layout.units.some(u => u.id === id) || !Number.isInteger(weight) || weight < -2 || weight > 2)
      voteEffectError('INVALID_PREFERENCE', 'Use weights from -2 to 2 for declared disjoint seat units');
  }
  const scope = layout.scopes.findIndex(s => s.id === scopeId && s.kind === 'national');
  if (scope < 0) voteEffectError('INVALID_SAMPLE', 'Scores require a declared national scope');
  return statistics.alternatives.map(alternative => {
    let lower = 0, upper = 0;
    for (const [unit, definition] of layout.units.entries()) {
      const weight = weights[definition.id] ?? 0;
      const at = layout.cells.findIndex(c => c.scope === scope && c.unit === unit);
      const mean = alternative.measures[at].mean;
      lower += weight * (weight >= 0 ? mean.lower : mean.upper);
      upper += weight * (weight >= 0 ? mean.upper : mean.lower);
    }
    const scale = 1e6 / statistics.increment;
    return { listId: alternative.listId, score: { lower: lower * scale, upper: upper * scale } };
  });
}
