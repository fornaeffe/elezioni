import { beforeEach, describe, expect, it, vi } from 'vitest';
import type { StoredResult } from '../core/result-record-types';
import type { ResultTable } from '../core/result-table';
import { candidateCatalogue, candidateOutcomes, type CandidateSlot, type FixedCandidate } from './candidate-results';
import { forgetCandidateResults, storedCandidateCatalogue, storedCandidateResults } from './stored-candidate-results';
import { createDefaultCommonPoliticsScenario } from './scenario/defaults';
import { REFORM, ROSATELLUM, type PoliticsScenario } from './scenario/schema';
import type { Mutable } from '../../../tests/fixtures/common-politics-input';

const source = vi.hoisted(() => ({ tables: [] as ResultTable[], reads: 0 }));
vi.mock('../core/result-store', () => ({ storedRows: async function* (_id: string, index: number) {
  source.reads++;
  const table = source.tables[index];
  for (const row of table.rows) yield table.columns.map(c => row[c] ?? null);
} }));
const slot: CandidateSlot = { chamber: 'camera', role: 'ordinary', location: 'test-college', locationName: 'Collegio prova',
  owner: { kind: 'list', id: 'list' }, position: 1, affiliationListId: 'list' };
const person: FixedCandidate = { id: 'person', name: 'Candidata prova', slots: [slot] };
function record(tables: ResultTable[], requested = 3): StoredResult {
  source.tables = tables;
  // Only immutable identity, manifest and table evidence are consumed here.
  return { id: 'test', owner: 'owner', result: { benchmark: { simulations: requested }, storage: {
    tables: tables.map(t => ({ name: t.name, columns: t.columns, rows: t.rows.length, chunks: t.rows.length ? 1 : 0 })),
    completedSimulations: 2, state: 'interrupted'
  } } } as StoredResult;
}
beforeEach(() => { forgetCandidateResults('test'); source.reads = 0; });

describe('saved candidate evidence', () => {
  it('streams once, reuses counts across selections, and invalidates on new evidence or deletion', async () => {
    const r = record([candidateCatalogue([person]), candidateOutcomes([
      { simulation: 1, candidate: person.id, outcome: 1, slots: [{ slot, outcome: 1 }] },
      { simulation: 2, candidate: person.id, outcome: 0, slots: [{ slot, outcome: 0 }] }
    ])]);
    const result = await storedCandidateResults(r), reads = source.reads;
    expect(result).toMatchObject({ available: true, legacy: false, requested: 3,
      candidates: [{ overall: { wins: 1, known: 2 }, slotResults: [{ counts: { wins: 1, known: 2 } }] }] });
    expect(await storedCandidateResults(r)).toBe(result);
    expect(source.reads).toBe(reads);
    r.result.storage!.state = 'complete';
    expect(await storedCandidateResults(r)).not.toBe(result);
    forgetCandidateResults(r.id);
    await storedCandidateResults(r);
    expect(source.reads).toBe(reads * 3);
  });
  it('preserves the catalogue before the first saved simulation, with entirely unknown outcomes', async () => {
    const r = record([candidateCatalogue([person])]);
    expect(await storedCandidateResults(r)).toMatchObject({ available: true,
      candidates: [{ overall: { wins: 0, known: 0 }, slotResults: [{ counts: { wins: 0, known: 0 } }] }] });
  });
  it('has no candidate section when every candidate is generated', async () => {
    expect(await storedCandidateCatalogue(record([candidateCatalogue([])]))).toEqual([]);
  });
  it('does not turn a missing legacy destination column into a zero probability', async () => {
    const s = createDefaultCommonPoliticsScenario() as Mutable<PoliticsScenario>, list = s.subjects.lists[0];
    const location = s.lawSettings[REFORM].filings.find(f => f.listId === list.id)!.locations.find(l => l.chamber === 'camera')!;
    s.candidates = [{ id: person.id, name: person.name, birthDate: '1970-01-01', birthDateOrigin: 'declared', gender: 'female', availability: { kind: 'available' } }];
    s.lawSettings[REFORM].placements = [{ id: 'p', candidateId: person.id, location, owner: { kind: 'list', id: list.id }, position: 1, affiliationListId: list.id, role: 'ordinary' }];
    const r = record([{ name: 'Seat entitlement and election locations', columns: ['Simulation', 'Chamber', 'Status', 'Candidate'],
      rows: [{ Simulation: 1, Chamber: 'camera', Status: 'filled', Candidate: person.id }] },
      { name: 'Reform runs', columns: ['Simulation', 'Status'], rows: [{ Simulation: 1, Status: 'complete' }] }]);
    r.politics = { checkpoint: null, run: { executedScenario: s } } as unknown as StoredResult['politics'];
    expect(await storedCandidateResults(r)).toMatchObject({ available: true, legacy: true, candidates: [{
      overall: { wins: 1, known: 1 }, slotResults: [{ counts: { wins: 0, known: 0 } }]
    }] });
  });
  it('rejects duplicate or malformed imported individual evidence', async () => {
    const o = { simulation: 1, candidate: person.id, outcome: 1 as const, slots: [{ slot, outcome: 1 as const }] };
    await expect(storedCandidateResults(record([candidateCatalogue([person]), candidateOutcomes([o, o])]))).rejects.toThrow();
    const malformed = candidateOutcomes([o]); malformed.rows[0].Slots = '{}';
    await expect(storedCandidateResults(record([candidateCatalogue([person]), malformed]))).rejects.toThrow('Invalid candidate evidence');
  });
  it('reconstructs fixed-slot probabilities from old reform final locations and leaves failed runs unknown', async () => {
    const s = createDefaultCommonPoliticsScenario() as Mutable<PoliticsScenario>, list = s.subjects.lists[0];
    const location = s.lawSettings[REFORM].filings.find(f => f.listId === list.id)!.locations.find(l => l.chamber === 'camera')!;
    s.candidates = [{ id: person.id, name: person.name, birthDate: '1970-01-01', birthDateOrigin: 'declared', gender: 'female', availability: { kind: 'available' } }];
    s.lawSettings[REFORM].placements = [{ id: 'p', candidateId: person.id, location, owner: { kind: 'list', id: list.id }, position: 1, affiliationListId: list.id, role: 'ordinary' }];
    const ledger: ResultTable = { name: 'Seat entitlement and election locations',
      columns: ['Simulation', 'Chamber', 'Category', 'Status', 'Candidate', 'Election college', 'Election list'], rows: [
        { Simulation: 1, Chamber: 'camera', Category: 'bonus', Status: 'filled', Candidate: person.id, 'Election college': location.code, 'Election list': list.id },
        { Simulation: 2, Chamber: 'camera', Category: 'ordinary', Status: 'filled', Candidate: 'random', 'Election college': location.code, 'Election list': list.id }
      ] };
    const r = record([ledger, { name: 'Reform runs', columns: ['Simulation', 'Status'], rows: [
      { Simulation: 1, Status: 'complete' }, { Simulation: 2, Status: 'complete' }, { Simulation: 3, Status: 'non-computable' }
    ] }]);
    r.politics = { checkpoint: null, run: { executedScenario: s } } as unknown as StoredResult['politics'];
    expect(await storedCandidateResults(r)).toMatchObject({ available: true, legacy: true, candidates: [{
      overall: { wins: 1, known: 2 }, slotResults: [{ counts: { wins: 1, known: 2 } }]
    }] });
    s.selection.scrutiny.id = ROSATELLUM;
    s.lawSettings[ROSATELLUM].placements = [{ ...s.lawSettings[REFORM].placements[0], location: {
      ...location, law: ROSATELLUM, level: 'plurinominal'
    }, role: 'plurinominal', minority: false }];
    s.lawSettings[ROSATELLUM].filings = [{ listId: list.id, locations: [s.lawSettings[ROSATELLUM].placements[0].location] }];
    forgetCandidateResults(r.id);
    expect(await storedCandidateResults(r)).toMatchObject({ available: false, legacy: false,
      candidates: [{ overall: { wins: 0, known: 0 } }] });
  });
});
