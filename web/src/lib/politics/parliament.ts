import type { StatisticsOverview, SeriesSummary } from '../results/statistics';
import type { PoliticsScenario } from './scenario/schema';
import type { ParliamentGroup } from '../results/parliament-layout';

/** Use the same requested-run denominator and confirmed lower bounds as the mean bars.
 * Rosatellum uni winners have support ownership, not personal list affiliation. */
export function parliamentGroups(overview: StatisticsOverview, chamber: 'camera' | 'senato',
  kind: 'list' | 'subject', isReform: boolean, lists: PoliticsScenario['subjects']['lists']): ParliamentGroup[] {
  if (overview.requested <= 0) return [];
  const series = overview.series.filter(s => s.chamber === chamber);
  const group = (s: SeriesSummary): ParliamentGroup => ({ id: s.id, name: s.name, color: s.color,
    mean: (s.electedKnown === overview.requested ? s.electedSum : s.confirmed) / overview.requested,
    minimum: s.electedKnown !== overview.requested });
  const groups = series.filter(s => s.kind === kind).map(group);
  if (!isReform && kind === 'list') {
    for (const subject of series.filter(s => s.kind === 'subject')) {
      const members = lists.filter(l => (l.coalitionId ? `coalition:${l.coalitionId}` : `list:${l.id}`) === subject.owner);
      const memberIds = new Set(members.map(l => `list:${l.id}`));
      const memberSeries = series.filter(s => s.kind === 'list' && memberIds.has(s.owner));
      // Subtract confirmed counts before dividing: the same saved runs feed both
      // summaries, even when requested simulations could not all be completed.
      const uninominal = subject.confirmed - memberSeries.reduce((sum, s) => sum + s.confirmed, 0);
      if (uninominal > 0 || subject.electedKnown !== overview.requested) groups.push({ id: `uninominal:${subject.id}`, name: `${subject.name} · uninominali`,
        color: subject.color, mean: uninominal / overview.requested,
        minimum: subject.electedKnown !== overview.requested || memberSeries.some(s => s.electedKnown !== overview.requested) });
    }
  }
  return groups;
}
