import { describe, expect, it } from 'vitest';
import { candidateAccumulator, candidateProbabilityLabel, fixedCandidates, placementSlot, type CandidateSlot, type FixedCandidate } from './candidate-results';
import { candidateObservations } from './candidate-result-adapters';
import { createDefaultCommonPoliticsScenario } from './scenario/defaults';
import { effectivePlacements } from './scenario/effective';
import { REFORM, type Placement, type PoliticsScenario } from './scenario/schema';
import type { Mutable } from '../../../tests/fixtures/common-politics-input';
import { completeScrutinyFixture } from './reform-2026/scrutiny.fixture';
import { runPoliticsReformScrutiny } from './reform-2026/scrutiny';

const slot: CandidateSlot = { chamber: 'camera', role: 'ordinary', location: 'A', locationName: 'Collegio A',
  owner: { kind: 'list', id: 'list' }, position: 1, affiliationListId: 'list' };
const person: FixedCandidate = { id: 'person', name: 'Maria Rossi', slots: [slot] };

describe('fixed candidate counts', () => {
  it('counts people once, retains zero winners and distinguishes missing runs and unknown outcomes', () => {
    const second = { ...slot, location: 'B' };
    const accumulator = candidateAccumulator([person, { ...person, id: 'never', name: person.name }], 5);
    accumulator.add({ simulation: 1, candidate: person.id, outcome: 1, slots: [{ slot, outcome: 1 }, { slot: second, outcome: 1 }] });
    accumulator.add({ simulation: 2, candidate: person.id, outcome: 0, slots: [{ slot, outcome: 0 }] });
    accumulator.add({ simulation: 3, candidate: person.id, outcome: null, slots: [{ slot, outcome: null }] });
    accumulator.add({ simulation: 4, candidate: person.id, outcome: null, slots: null });
    accumulator.add({ simulation: 1, candidate: 'never', outcome: 0, slots: [{ slot, outcome: 0 }] });
    const [result, never] = accumulator.results();
    expect(result.overall).toEqual({ wins: 1, known: 2 });
    expect(result.slotResults.map(s => s.counts)).toEqual([{ wins: 1, known: 2 }, { wins: 1, known: 3 }]);
    expect(candidateProbabilityLabel(result.overall, 5)).toBe('20%–80%');
    expect(never.overall).toEqual({ wins: 0, known: 1 });
    expect(candidateProbabilityLabel({ wins: 0, known: 5 }, 5)).toBe('0%');
    expect(candidateProbabilityLabel({ wins: 0, known: 0 }, 5)).toBe('n.d.');
  });
  it('treats a subsequently discovered generated slot as absent in earlier known filings', () => {
    const accumulator = candidateAccumulator([person], 2), generated = { ...slot, location: 'generated' };
    accumulator.add({ simulation: 1, candidate: person.id, outcome: 0, slots: [{ slot, outcome: 0 }] });
    accumulator.add({ simulation: 2, candidate: person.id, outcome: 1, slots: [{ slot, outcome: 0 }, { slot: generated, outcome: 1 }] });
    expect(accumulator.results()[0].slotResults[1].counts).toEqual({ wins: 1, known: 2 });
  });
  it('rejects duplicate, unknown, out-of-range and contradictory evidence', () => {
    const observation = { simulation: 1, candidate: person.id, outcome: 0 as const, slots: [{ slot, outcome: 0 as const }] };
    const a = candidateAccumulator([person], 1); a.add(observation);
    expect(() => a.add(observation)).toThrow();
    expect(() => candidateAccumulator([person], 1).add({ ...observation, simulation: 2 })).toThrow();
    expect(() => candidateAccumulator([person], 1).add({ ...observation, candidate: 'random' })).toThrow();
    expect(() => candidateAccumulator([person], 1).add({ ...observation, slots: [{ slot, outcome: 1 }] })).toThrow();
  });
  it('lists active pins only, excludes an unused identity and inactive chamber, preserves homonyms by ID', () => {
    const s = createDefaultCommonPoliticsScenario() as Mutable<PoliticsScenario>, list = s.subjects.lists[0];
    const location = s.lawSettings[REFORM].filings.find(f => f.listId === list.id)!.locations.find(l => l.chamber === 'camera')!;
    s.renewal = 'camera';
    s.candidates = ['one', 'two', 'unused'].map(id => ({ id, name: 'Omonimo', birthDate: '1970-01-01', birthDateOrigin: 'declared', gender: 'female', availability: { kind: 'available' } }));
    const p: Placement = { id: 'pin', candidateId: 'one', location, owner: { kind: 'list', id: list.id }, position: 1, affiliationListId: list.id, role: 'ordinary' };
    s.lawSettings[REFORM].placements = [p, { ...p, id: 'pin2', candidateId: 'two', position: 2 },
      { ...p, id: 'inactive', candidateId: 'unused', location: { ...location, chamber: 'senato' } }];
    expect(fixedCandidates(s, effectivePlacements(s, REFORM)).map(c => c.id)).toEqual(['one', 'two']);
    expect(placementSlot(p).position).toBe(1);
    s.lawSettings[REFORM].placements = [];
    expect(fixedCandidates(s, effectivePlacements(s, REFORM))).toEqual([]);
  });
});

it('uses final reform options and actual recovery destinations, including a bonus seat recovered through an ordinary slot', () => {
  const input = completeScrutinyFixture(60);
  if (input.renewal.kind !== 'joint') throw new Error();
  const ch = input.renewal.camera, slate = ch.ordinarySlates.find(s => ch.bonusSlates.some(b => b.candidates.some(c => c.candidateId === s.candidateIds[0])))!;
  const bonus = ch.bonusSlates.find(b => b.candidates.some(c => c.candidateId === slate.candidateIds[0]))!;
  const id = slate.candidateIds[0], s = createDefaultCommonPoliticsScenario();
  const candidates: FixedCandidate[] = [{ id, name: id, slots: [] }];
  const request = { algorithmId: REFORM, simulationId: input.simulationId, input } as const;
  const legal = runPoliticsReformScrutiny(input);
  const original = legal.seats.find(s => s.status === 'filled' && s.candidateId === id)!;
  expect(original.status).toBe('filled');
  if (original.status !== 'filled') throw new Error();
  const result = { algorithmId: REFORM, simulationId: input.simulationId, result: { ...legal, seats: [
    { ...original, category: 'bonus' as const, electedAt: { ...original.electedAt, territoryId: bonus.territoryId,
      collegeId: slate.collegeId, listId: slate.listId, subject: { kind: 'list' as const, id: slate.listId } } }
  ] } } as const;
  const observation = candidateObservations(candidates, s, input.simulationId, request, result)[0];
  expect(observation.outcome).toBe(1);
  expect(observation.slots?.find(s => s.slot.role === 'ordinary')?.outcome).toBe(1);
  expect(observation.slots?.find(s => s.slot.role === 'bonus')?.outcome).toBe(0);
  const failed = candidateObservations(candidates, s, input.simulationId, request)[0];
  expect(failed.outcome).toBeNull();
  expect(failed.slots?.every(s => s.outcome === null)).toBe(true);
  expect(candidateObservations(candidates, s, 2)[0].slots).toBeNull();
});
