import type { StatisticsOverview } from '../results/statistics';
import { parliamentLayout, type ParliamentGroup } from '../results/parliament-layout';
import type { Chamber } from './scenario/schema';
import type { MajorityCatalogue, MajorityUnit } from './majority';

export interface SelectableParliamentGroup extends ParliamentGroup {
  unitIds: string[];
}

export type ParliamentSelection = boolean | 'mixed';

/** Sum unrounded unit means, including units hidden inside partial coalitions. */
export function parliamentSelectedMean(catalogue: MajorityCatalogue, ids: readonly string[], chamber: Chamber) {
  const units = catalogue.units.filter(u => ids.includes(u.id));
  const means = units.flatMap(u => u.means[chamber] === undefined ? [] : [u.means[chamber]!]);
  return {
    mean: means.length ? means.reduce((sum, mean) => sum + mean, 0) : null,
    minimum: means.length < units.length || units.some(u => u.minimum),
  };
}

/** Round and position the disjoint units once, then relabel their seats.
 * Aggregating means before rounding can transfer a seat between unrelated units.
 * Groups partition the same units in either view, even when not contiguous. */
export function parliamentGroupLayout(units: readonly SelectableParliamentGroup[],
  groups: readonly SelectableParliamentGroup[]) {
  const layout = parliamentLayout(units.map(u => u.mean ?? 0));
  const owners = new Map(groups.flatMap((g, index) => g.unitIds.map(id => [id, index] as const)));
  return { ...layout, dots: layout.dots.map(dot => ({ ...dot, group: owners.get(units[dot.group].id)! })) };
}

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
