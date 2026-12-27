/** Portable evidence for named people, independent of the selected scrutiny. */
import { array, literal, nullable, object, positive, text, type Infer, type Schema } from '../core/json-shape';
import type { ResultTable } from '../core/result-table';
import { chamberShape, subjectShape, type Placement, type PoliticsScenario } from './scenario/schema';

export const candidateCatalogueTable = 'Fixed candidate catalogue v1';
export const candidateOutcomesTable = 'Fixed candidate outcomes v1';
export const slotShape = object({ chamber: chamberShape, role: literal('ordinary', 'bonus', 'special', 'uninominal', 'plurinominal'),
  location: text, locationName: text, owner: subjectShape, position: nullable(positive), affiliationListId: nullable(text) });
export type CandidateSlot = Infer<typeof slotShape>;
export const outcomeShape = nullable(literal(0, 1));
export type CandidateOutcome = Infer<typeof outcomeShape>;
export const slotOutcomeShape = object({ slot: slotShape, outcome: outcomeShape });
export type CandidateSlotOutcome = Infer<typeof slotOutcomeShape>;
export interface FixedCandidate { id: string; name: string; slots: readonly CandidateSlot[] }
export interface CandidateObservation {
  simulation: number; candidate: string; outcome: CandidateOutcome;
  /** null means even the generated filings are unknown (e.g. generation failed).
   * Otherwise omitted slots were not filed in this run and have outcome zero. */
  slots: readonly CandidateSlotOutcome[] | null;
}
export interface CandidateCounts { wins: number; known: number }
export interface CandidateResult extends FixedCandidate {
  overall: CandidateCounts;
  slotResults: { slot: CandidateSlot; counts: CandidateCounts }[];
}
export interface CandidateResults {
  requested: number; available: boolean; legacy: boolean; candidates: CandidateResult[];
}
export function slotKey(s: CandidateSlot): string {
  return JSON.stringify([s.chamber, s.role, s.location, s.owner.kind, s.owner.id, s.position]);
}
export function placementSlot(p: Placement, name = p.location.code): CandidateSlot {
  return { chamber: p.location.chamber, role: p.role, location: p.location.code, locationName: name,
    owner: p.owner, position: p.position, affiliationListId: p.affiliationListId };
}
export function fixedCandidates(s: PoliticsScenario, placements: readonly Placement[],
  name?: (p: Placement) => string): FixedCandidate[] {
  const people = new Map<string, FixedCandidate>();
  for (const p of placements) {
    const person = people.get(p.candidateId) ?? { id: p.candidateId,
      name: s.candidates.find(c => c.id === p.candidateId)!.name, slots: [] };
    person.slots = [...person.slots, placementSlot(p, name?.(p))]; people.set(person.id, person);
  }
  return [...people.values()].sort((a, b) => a.name.localeCompare(b.name, 'it') || a.id.localeCompare(b.id));
}
export function candidateCatalogue(candidates: readonly FixedCandidate[]): ResultTable {
  return { name: candidateCatalogueTable, columns: ['Candidate', 'Name', 'Slots'],
    rows: candidates.map(c => ({ Candidate: c.id, Name: c.name, Slots: JSON.stringify(c.slots) })) };
}
export function candidateOutcomes(observations: readonly CandidateObservation[]): ResultTable {
  return { name: candidateOutcomesTable, columns: ['Simulation', 'Candidate', 'Outcome', 'Slots'],
    rows: observations.map(o => ({ Simulation: o.simulation, Candidate: o.candidate, Outcome: o.outcome,
      Slots: o.slots === null ? null : JSON.stringify(o.slots) })) };
}
export function parseCandidateJson<T>(value: unknown, shape: Schema<T>): T {
  if (typeof value !== 'string') throw new Error('Missing candidate evidence');
  const parsed: unknown = JSON.parse(value);
  if (!shape.check(parsed, '$', [])) throw new Error('Invalid candidate evidence');
  return parsed as T;
}
export const candidateSlotsShape = array(slotShape);
export const candidateSlotOutcomesShape = array(slotOutcomeShape);

/** Streaming O(candidates + distinct slots) counters. Missing runs remain unknown;
 * a slot discovered later was absent, hence zero, in earlier known filings. */
export function candidateAccumulator(candidates: readonly FixedCandidate[], requested: number) {
  const states = new Map(candidates.map(c => [c.id, { candidate: c, last: 0, filings: 0,
    overall: { wins: 0, known: 0 }, slots: new Map(c.slots.map(slot => [slotKey(slot), { slot, wins: 0, unknown: 0 }])) }]));
  return {
    add(o: CandidateObservation) {
      const state = states.get(o.candidate);
      if (!state || !Number.isSafeInteger(o.simulation) || o.simulation <= state.last || o.simulation > requested ||
        !outcomeShape.check(o.outcome, '$', [])) throw new Error('Invalid, duplicate or unordered candidate observation');
      state.last = o.simulation;
      if (o.outcome !== null) { state.overall.known++; state.overall.wins += o.outcome; }
      if (o.slots === null) return;
      state.filings++;
      const seen = new Set<string>();
      for (const { slot, outcome } of o.slots) {
        const key = slotKey(slot);
        if (seen.has(key) || !slotOutcomeShape.check({ slot, outcome }, '$', [])) throw new Error('Invalid or duplicate candidate slot');
        seen.add(key);
        const entry = state.slots.get(key) ?? { slot, wins: 0, unknown: 0 };
        if (outcome === null) entry.unknown++; else entry.wins += outcome;
        state.slots.set(key, entry);
      }
      if (o.slots.some(s => s.outcome === 1) && o.outcome !== 1 ||
        o.outcome === 0 && o.slots.some(s => s.outcome === null)) throw new Error('Contradictory candidate outcome');
    },
    results(): CandidateResult[] {
      return [...states.values()].map(s => ({ ...s.candidate, overall: { ...s.overall },
        slotResults: [...s.slots.values()].map(v => ({ slot: v.slot, counts: { wins: v.wins, known: s.filings - v.unknown } })) }));
    }
  };
}
export function candidateProbabilityLabel(counts: CandidateCounts, requested: number): string {
  if (!requested || !counts.known) return 'n.d.';
  const percent = (n: number) => `${(100 * n / requested).toLocaleString('it-IT', { maximumFractionDigits: 1 })}%`;
  return counts.known === requested ? percent(counts.wins) : `${percent(counts.wins)}–${percent(counts.wins + requested - counts.known)}`;
}
