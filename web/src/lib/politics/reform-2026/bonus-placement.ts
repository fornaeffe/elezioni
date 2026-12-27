import type { Candidate } from './input';
import type { ReformCandidateTemplate } from './generation-types';

export interface OrdinaryPlan {
  collegeId: string;
  territoryId: string;
  listId: string;
  startsFemale?: boolean;
  people: (Candidate | undefined)[];
}
export interface BonusPerson { template: ReformCandidateTemplate; listId: string }
export interface BonusPlacement {
  /** One witness prefix per ordinary slate; extra ordinary uses need no prefix. */
  prefixes: number[];
  startsFemale: boolean[];
  traversalCost: number;
}

/** Enumerate legal witness prefixes, preferring the supplied college traversal.
 * Keep one construction for each reachable female count. Supplied ordinary
 * people without the corresponding explicit bonus declaration block the prefix,
 * never get promoted automatically. Every supplied bonus person must already
 * occur in a qualifying explicit ordinary position; blanks are synthetic only.
 * Names may repeat in ordinary slates, not bonus slots.
 * C19(4)/S9(5): one qualifying local prefix suffices; C19(2): five ordinary uses. */
export function bonusPlacementOptions(plans: readonly OrdinaryPlan[],
  required: readonly BonusPerson[], count: number): Map<number, BonusPlacement> {
  const result = new Map<number, BonusPlacement>();
  const requiredIds = new Set(required.map(p => p.template.candidate.id));
  if (requiredIds.size > count) return result;
  const limits = plans.map(p => {
    const blocked = p.people.findIndex(person => person && !requiredIds.has(person.id));
    return blocked < 0 ? 7 : blocked;
  });
  // Named bonus witnesses must already exist in the user's ordinary filings.
  if (required.some(person => !plans.some(p => p.people.some(c => c?.id === person.template.candidate.id)))) return result;
  const vectors: number[][] = [];
  function enumerate(prefixes: number[], selected: Set<string>, blanks: number) {
    if (selected.size + blanks > count) return;
    const index = prefixes.length;
    if (index === plans.length) {
      if (selected.size === requiredIds.size && selected.size + blanks === count) vectors.push(prefixes);
      return;
    }
    const ids = new Set(selected);
    for (let length = 0, empty = blanks; length <= limits[index]; length++) {
      enumerate([...prefixes, length], new Set(ids), empty);
      const person = plans[index].people[length];
      if (person && requiredIds.has(person.id)) ids.add(person.id);
      if (!person) empty++;
    }
  }
  enumerate([], new Set(), 0);
  // Lexicographically prefer taking the earliest traversal slot. With no
  // constraints this is precisely heads first, then second positions, etc.
  vectors.sort((a, b) => {
    for (let level = 0; level < 7; level++) for (let i = 0; i < plans.length; i++) {
      const difference = Number(b[i] > level) - Number(a[i] > level);
      if (difference) return difference;
    }
    return 0;
  });
  for (const [traversalCost, prefixes] of vectors.entries()) {
    const blanks: { plan: number; position: number }[] = [];
    for (let level = 0; level < 7; level++) for (const [i, p] of plans.entries()) {
      if (prefixes[i] > level && !p.people[level]) blanks.push({ plan: i, position: level });
    }
    const starts = plans.map(p => p.startsFemale);
    const free = plans.flatMap((p, i) => starts[i] === undefined && prefixes[i] > 0 ? [i] : []);
    function orient(index: number): void {
      if (index < free.length) {
        // Stable neutral preference; both orientations are available to the
        // national gender planner, with no need to reroll a simulation.
        starts[free[index]] = true; orient(index + 1);
        starts[free[index]] = false; orient(index + 1);
        starts[free[index]] = undefined; return;
      }
      let female = required.filter(p => p.template.candidate.gender === 'female').length;
      for (const slot of blanks) {
        if (starts[slot.plan] !== (slot.position % 2 === 1)) female++;
      }
      if (!result.has(female)) result.set(female, { prefixes: [...prefixes], traversalCost,
        startsFemale: starts.map((v, i) => v ?? plans[i].startsFemale ?? true) });
    }
    orient(0);
    if (result.size === count + 1) break;
  }
  return result;
}
