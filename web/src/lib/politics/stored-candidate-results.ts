import type { StoredResult } from '../core/result-record-types';
import { storedRows } from '../core/result-store';
import type { ResultTable } from '../core/result-table';
import { candidateAccumulator, candidateCatalogueTable, candidateOutcomesTable, candidateSlotsShape,
  candidateSlotOutcomesShape, fixedCandidates, outcomeShape, parseCandidateJson,
  slotKey, type CandidateObservation, type CandidateResults, type CandidateSlot, type FixedCandidate } from './candidate-results';
import { effectivePlacements, type GeographyRelation } from './scenario/effective';
import { REFORM } from './scenario/schema';

type Row = ResultTable['rows'][number];
async function* rows(record: StoredResult, name: string) {
  const index = record.result.storage!.tables.findIndex(t => t.name === name);
  if (index < 0) return;
  const columns = record.result.storage!.tables[index].columns;
  for await (const cells of storedRows(record.id, index, { prefetch: true }))
    yield Object.fromEntries(columns.map((c, i) => [c, cells[i]])) as Row;
}
const has = (record: StoredResult, name: string) => record.result.storage!.tables.some(t => t.name === name);
const ledgerColumns = (record: StoredResult) => new Set(record.result.storage!.tables.find(t => t.name === 'Seat entitlement and election locations')?.columns ?? []);
const requiredText = (r: Row, column: string): string => {
  if (typeof r[column] !== 'string' || !r[column]) throw new Error(`Invalid candidate ${column}`);
  return r[column];
};
export async function storedCandidateCatalogue(record: StoredResult): Promise<FixedCandidate[]> {
  if (has(record, candidateCatalogueTable)) {
    const candidates: FixedCandidate[] = [], ids = new Set<string>();
    for await (const row of rows(record, candidateCatalogueTable)) {
      const id = requiredText(row, 'Candidate');
      if (ids.has(id)) throw new Error('Duplicate fixed candidate');
      ids.add(id);
      const slots = parseCandidateJson(row.Slots, candidateSlotsShape);
      if (!slots.length || new Set(slots.map(slotKey)).size !== slots.length) throw new Error('Empty or duplicate fixed candidate slots');
      candidates.push({ id, name: requiredText(row, 'Name'), slots });
    }
    return candidates.sort((a, b) => a.name.localeCompare(b.name, 'it') || a.id.localeCompare(b.id));
  }
  const s = record.politics?.run.executedScenario;
  if (!s) return [];
  const law = s.selection.scrutiny.id, relations: GeographyRelation[] = [], names = new Map<string, string>();
  // Old reform archives retain the territorial crosswalk. Never fetch newer
  // geography or infer a relationship from equal-looking college codes.
  if (law === REFORM) for await (const row of rows(record, 'Seat endowments by college')) {
    if (row.Chamber !== 'camera' && row.Chamber !== 'senato') throw new Error('Invalid candidate geography');
    const base = { law: REFORM, chamber: row.Chamber, geographyVersion: s.data.lawAssets[REFORM].geography.version } as const;
    const territory = requiredText(row, 'Territory'), college = requiredText(row, 'College');
    relations.push({ parent: { ...base, level: 'territory', code: territory }, child: { ...base, level: 'college', code: college } });
    names.set(`${row.Chamber}:${college}`, String(row['College name'] ?? college));
    names.set(`${row.Chamber}:${territory}`, String(row['Territory name'] ?? territory));
  }
  return fixedCandidates(s, effectivePlacements(s, law, relations), p => names.get(`${p.location.chamber}:${p.location.code}`) ?? p.location.code);
}

/** Old reform ledgers prove final elections and fixed-slot destinations, but do
 * not retain all generated filings. Only the declared slots can be detailed. */
export async function* legacyCandidateObservations(record: StoredResult, candidates: readonly FixedCandidate[]): AsyncGenerator<CandidateObservation> {
  const columns = ledgerColumns(record);
  const slotKnown = (s: CandidateSlot) => (s.role === 'bonus' ? ['Election college', 'Election territory', 'Election subject'] :
    s.role === 'special' ? ['Election college', 'Category'] : ['Election college', 'Election list']).every(c => columns.has(c));
  const runs = new Map<number, string>();
  for await (const row of rows(record, 'Reform runs')) runs.set(Number(row.Simulation), String(row.Status));
  const people = new Map(candidates.map(c => [c.id, c]));
  let simulation = 0;
  let winners = new Map<string, Row[]>();
  function observations(): CandidateObservation[] {
    return candidates.map(c => {
      const elected = winners.get(c.id) ?? [], complete = runs.get(simulation) === 'complete';
      const slots = c.slots.map(slot => ({ slot, outcome: elected.some(row => row.Chamber === slot.chamber &&
        (slot.role === 'bonus' ? row['Election college'] === null && row['Election territory'] === slot.location &&
          row['Election subject'] === `${slot.owner.kind}:${slot.owner.id}` :
          row['Election college'] === slot.location && (slot.role === 'special' ? row.Category === 'special-uninominal' : row['Election list'] === slot.owner.id))) ? 1 as const : complete && (!elected.length || slotKnown(slot)) ? 0 as const : null }));
      // Overall is independent of slot matching: old recovery evidence may not
      // identify a declared position, yet still proves this person's election.
      return { simulation, candidate: c.id, outcome: elected.length ? 1 : complete ? 0 : null, slots };
    });
  }
  for await (const row of rows(record, 'Seat entitlement and election locations')) {
    const id = Number(row.Simulation);
    if (!Number.isSafeInteger(id) || id < 1 || id < simulation) throw new Error('Invalid legacy candidate simulation');
    if (id !== simulation) {
      if (simulation) { yield* observations(); runs.delete(simulation); }
      simulation = id; winners = new Map();
    }
    if (row.Status === 'filled' && typeof row.Candidate === 'string' && people.has(row.Candidate)) {
      const elected = winners.get(row.Candidate) ?? []; elected.push(row); winners.set(row.Candidate, elected);
    }
  }
  if (simulation) { yield* observations(); runs.delete(simulation); }
  // Complete zero-seat ledgers are not sufficient evidence for individual
  // outcomes. Missing/failed runs stay unknown rather than becoming zero.
}

const cache = new Map<string, { fingerprint: string; value: Promise<CandidateResults> }>();
export function forgetCandidateResults(id: string) { cache.delete(id); }
export async function storedCandidateResults(record: StoredResult): Promise<CandidateResults> {
  const fingerprint = JSON.stringify([record.owner, record.result.storage]);
  const previous = cache.get(record.id);
  if (previous?.fingerprint === fingerprint) return previous.value;
  const value = (async () => {
    const candidates = await storedCandidateCatalogue(record), requested = record.result.benchmark.simulations;
    const accumulator = candidateAccumulator(candidates, requested);
    const modern = has(record, candidateCatalogueTable) || has(record, candidateOutcomesTable);
    const legacy = !modern && record.politics?.run.executedScenario.selection.scrutiny.id === REFORM &&
      ['Simulation', 'Chamber', 'Status', 'Candidate'].every(c => ledgerColumns(record).has(c)) && has(record, 'Reform runs');
    if (modern) for await (const row of rows(record, candidateOutcomesTable)) {
      if (!outcomeShape.check(row.Outcome, '$', [])) throw new Error('Invalid candidate outcome');
      accumulator.add({ simulation: Number(row.Simulation), candidate: requiredText(row, 'Candidate'),
        outcome: row.Outcome as CandidateObservation['outcome'], slots: row.Slots === null ? null : parseCandidateJson(row.Slots, candidateSlotOutcomesShape) });
    }
    else if (legacy) for await (const observation of legacyCandidateObservations(record, candidates)) accumulator.add(observation);
    return { requested, available: modern || legacy, legacy, candidates: accumulator.results() };
  })();
  cache.set(record.id, { fingerprint, value });
  // Small rebuildable worker-local cache; never retain unbounded past sessions.
  if (cache.size > 4) cache.delete(cache.keys().next().value!);
  try { return await value; } catch (error) { if (cache.get(record.id)?.value === value) cache.delete(record.id); throw error; }
}
