import type { StatisticsOverview } from '../results/statistics';
import type { ParliamentGroup } from '../results/parliament-layout';
import type { Chamber } from './scenario/schema';
import type { MajorityCatalogue, MajorityUnit } from './majority';

export interface SelectableParliamentGroup extends ParliamentGroup {
  unitIds: string[];
}

export type ParliamentSelection = boolean | 'mixed';

/** Display the same disjoint units used by the majority service, in either view.
 * Reform subject/entitlement totals are not personal affiliations, and Rosatellum
 * standalone units already include their uninominal seats. */
export function parliamentGroups(overview: StatisticsOverview, catalogue: MajorityCatalogue,
  chamber: Chamber, kind: 'list' | 'subject'): SelectableParliamentGroup[] {
  if (overview.requested <= 0 || !catalogue.chambers.includes(chamber)) return [];
  const series = overview.series.filter(s => s.chamber === chamber);
  const color = (owner: string, kind: 'list' | 'subject') =>
    series.find(s => s.owner === owner && s.kind === kind)?.color
    ?? overview.series.find(s => s.owner === owner && s.kind === kind)?.color ?? '#64748b';
  function group(id: string, name: string, color: string, units: MajorityUnit[]): SelectableParliamentGroup {
    const means = units.flatMap(u => u.means[chamber] === undefined ? [] : [u.means[chamber]!]);
    return { id, name, color, unitIds: units.map(u => u.id),
      mean: means.length ? means.reduce((sum, n) => sum + n, 0) : null,
      minimum: means.length < units.length || units.some(u => u.minimum) };
  }
  const unitGroup = (u: MajorityUnit) => group(u.id, u.name,
    u.kind === 'uninominal' ? color(`coalition:${u.coalition}`, 'subject') : color(u.id, 'list'), [u]);
  if (kind === 'list') return catalogue.units.map(unitGroup);
  return [
    ...catalogue.coalitions.flatMap(c => {
      const units = catalogue.units.filter(u => u.coalition === c.id);
      return units.length ? [group(`coalition:${c.id}`, c.name, color(`coalition:${c.id}`, 'subject'), units)] : [];
    }),
    ...catalogue.units.filter(u => u.coalition === null).map(unitGroup),
  ];
}

export function parliamentSelection(unitIds: readonly string[], selected: readonly string[]): ParliamentSelection {
  const count = unitIds.filter(id => selected.includes(id)).length;
  return count === 0 ? false : count === unitIds.length ? true : 'mixed';
}

/** Complete a partial group first; removing a complete group preserves other units. */
export function toggleParliamentGroup(unitIds: readonly string[], selected: readonly string[]): string[] {
  return parliamentSelection(unitIds, selected) === true
    ? [...new Set(selected.filter(id => !unitIds.includes(id)))]
    : [...new Set([...selected, ...unitIds])];
}
