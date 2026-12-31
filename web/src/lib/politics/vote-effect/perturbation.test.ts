import { describe, expect, it } from 'vitest';
import { completeScrutinyFixture, coalitionScrutinyFixture } from '../reform-2026/scrutiny.fixture';
import { validateReformScrutinyInput } from '../reform-2026/validation';
import { ordinaryBallotTotal, specialBallotTotal, taaPhysicalListVotes } from '../reform-2026/ballot-counts';
import { OTHER_LIST_ID, OTHER_LIST_NAME } from '../../core/other-list';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { runPoliticsSimulation, type PoliticsSimulationRequest } from '../simulation-scrutiny';
import { reformVoteEffectAdapter } from './reform';
import { createVoteEffectSnapshot, createVoteEffectRequest } from './snapshot';
import { voteEffectBallotCounts, perturbVoteEffectInput } from './perturbation';
import { voteEffectFixture } from './vote-effect.fixture';
import { distributeBonusOnlyVotes } from '../reform-2026/attribution';
import { createSeededDrawContext } from '../reform-2026/ties';
import type { OrdinaryVotes } from '../reform-2026/input';

const reformBase = () => {
  const input = completeScrutinyFixture();
  if (input.renewal.kind !== 'joint') throw new Error('Expected joint fixture');
  return { algorithmId: REFORM, simulationId: input.simulationId, input } as const;
};

describe('reform physical perturbations', () => {
  it.each([true, false])('keeps preferences, people, links and untouched rows (empty combination already present=%s)', empty => {
    const base = reformBase();
    if (base.input.renewal.kind !== 'joint') throw new Error();
    const c = base.input.renewal.camera, slate = c.ordinarySlates.find(s => s.collegeId === 'P00' && s.listId === 'A')!;
    const votes = c.ordinaryVotes.find(r => r.collegeId === 'P00')!.votes;
    if (votes.kind !== 'attributed' || slate.preferences.kind !== 'counts') throw new Error();
    const budget = votes.listVotes.find(l => l.listId === 'A')!.votes;
    slate.preferences = { ...slate.preferences, counts: slate.preferences.counts.map((p, i) => ({ ...p, count: !empty && i === 0 ? budget : 0 })),
      validity: { kind: 'combinations', ballots: [{ candidateIds: empty ? [] : [slate.candidateIds[1]], count: budget }] } };
    const before = structuredClone(base);
    const changed = reformVoteEffectAdapter.perturb(base, 'A', [{ chamber: 'camera', collegeId: 'P00', inputCode: 'P00', votes: 10 }]);
    expect(validateReformScrutinyInput(changed.input).valid).toBe(true);
    if (changed.input.renewal.kind !== 'joint') throw new Error();
    const after = changed.input.renewal.camera;
    const prefs = after.ordinarySlates.find(s => s.collegeId === 'P00' && s.listId === 'A')!.preferences;
    expect(prefs).toMatchObject({ counts: slate.preferences.counts, validity: { ballots: empty
      ? [{ candidateIds: [], count: budget + 10 }] : [{ candidateIds: [slate.candidateIds[1]], count: budget }, { candidateIds: [], count: 10 }] } });
    expect(changed.input.candidates).toEqual(base.input.candidates);
    expect(changed.input.bonusLinks).toEqual(base.input.bonusLinks);
    expect(changed.input.randomness).toEqual(base.input.randomness);
    expect(changed.input.renewal.senato).toEqual(base.input.renewal.senato);
    expect(after.ordinaryVotes.filter(r => r.collegeId !== 'P00')).toEqual(c.ordinaryVotes.filter(r => r.collegeId !== 'P00'));
    expect(base).toEqual(before);
  });
  it('preserves bonus-only components and reuses the ordinary sequential scrutiny streams', () => {
    const base = reformBase();
    if (base.input.renewal.kind !== 'joint') throw new Error();
    const row = base.input.renewal.camera.ordinaryVotes.find(r => r.collegeId === 'P00')!;
    if (row.votes.kind !== 'attributed') throw new Error();
    row.votes = { kind: 'components', directListVotes: row.votes.listVotes,
      bonusOnlyVotes: [{ subject: { kind: 'list', id: 'A' }, votes: 100 }], provenance: row.votes.provenance };
    const changed = reformVoteEffectAdapter.perturb(base, 'A', [{ chamber: 'camera', collegeId: 'P00', inputCode: 'P00', votes: 10 }]);
    if (changed.input.renewal.kind !== 'joint') throw new Error();
    const after = changed.input.renewal.camera.ordinaryVotes.find(r => r.collegeId === 'P00')!.votes;
    expect(after).toMatchObject({ kind: 'components', bonusOnlyVotes: row.votes.bonusOnlyVotes });
    expect(ordinaryBallotTotal(after) - ordinaryBallotTotal(row.votes)).toBe(10);
    expect(runPoliticsSimulation(changed)).toEqual(runPoliticsSimulation(changed));
  });
  it('updates candidate totals, the TAA view and its preference certificate exactly once', () => {
    const base = reformBase();
    if (base.input.renewal.kind !== 'joint') throw new Error();
    const c = base.input.renewal.camera, row = c.specialVotes.find(r => r.collegeId === 'T0')!;
    const a = c.specialCandidatures.find(s => s.collegeId === 'T0' && s.affiliationListId === 'A')!;
    if (row.votes.kind !== 'attributed') throw new Error();
    row.votes = { kind: 'components', directListVotes: row.votes.listVotes, provenance: row.votes.provenance,
      candidateTotals: row.votes.candidateTotals.map(p => ({ ...p, votes: p.votes + (p.candidateId === a.candidateId ? 13 : 0) })),
      candidateOnlyVotes: row.votes.candidateTotals.map(p => ({ candidateId: p.candidateId, votes: p.candidateId === a.candidateId ? 13 : 0 })) };
    const slate = c.ordinarySlates.find(s => s.collegeId === 'TP' && s.listId === 'A')!;
    if (slate.preferences.kind !== 'counts') throw new Error();
    const budget = taaPhysicalListVotes(c, 'TP', ['A'])[0].votes;
    slate.preferences = { ...slate.preferences, counts: slate.preferences.counts.map(p => ({ ...p, count: 0 })),
      validity: { kind: 'combinations', ballots: [{ candidateIds: [], count: budget }] } };
    const before = structuredClone(base);
    const changed = reformVoteEffectAdapter.perturb(base, 'A', [{ chamber: 'camera', collegeId: 'T0', inputCode: 'T0', votes: 10 }]);
    if (changed.input.renewal.kind !== 'joint') throw new Error();
    const after = changed.input.renewal.camera, physical = after.specialVotes.find(r => r.collegeId === 'T0')!;
    expect(physical.votes).toMatchObject({ kind: 'components', candidateOnlyVotes: row.votes.candidateOnlyVotes });
    expect(physical.votes.candidateTotals.find(p => p.candidateId === a.candidateId)!.votes)
      .toBe(row.votes.candidateTotals.find(p => p.candidateId === a.candidateId)!.votes + 10);
    expect(specialBallotTotal(after, 'T0', physical.votes) - specialBallotTotal(c, 'T0', row.votes)).toBe(10);
    expect(taaPhysicalListVotes(after, 'TP', ['A'])[0].votes).toBe(budget + 10);
    expect(after.ordinarySlates.find(s => s.collegeId === 'TP' && s.listId === 'A')!.preferences)
      .toMatchObject({ validity: { ballots: [{ candidateIds: [], count: budget + 10 }] } });
    expect(validateReformScrutinyInput(changed.input).valid).toBe(true);
    expect(base).toEqual(before);
  });
  it('lets scrutiny reattribute existing coalition-only ballots after the direct increment', () => {
    const input = coalitionScrutinyFixture();
    if (input.renewal.kind !== 'joint') throw new Error();
    const chamber = input.renewal.camera, row = chamber.ordinaryVotes.find(r => r.collegeId === 'P00')!;
    if (row.votes.kind !== 'attributed') throw new Error();
    row.votes = { kind: 'components', directListVotes: row.votes.listVotes, provenance: row.votes.provenance,
      bonusOnlyVotes: [{ subject: { kind: 'coalition', id: 'G' }, votes: 100 }] };
    const changed = reformVoteEffectAdapter.perturb({ algorithmId: REFORM, simulationId: input.simulationId, input }, 'A',
      [{ chamber: 'camera', collegeId: 'P00', inputCode: 'P00', votes: 1000 }]);
    if (changed.input.renewal.kind !== 'joint') throw new Error();
    const afterVotes = changed.input.renewal.camera.ordinaryVotes.find(r => r.collegeId === 'P00')!.votes;
    const attribute = (votes: OrdinaryVotes) => distributeBonusOnlyVotes({ chamber: 'camera', simulationId: input.simulationId,
      collegeId: 'P00', coalitions: chamber.coalitions, votes }, createSeededDrawContext('paired', 'ordinary'));
    const before = attribute(row.votes), after = attribute(afterVotes);
    expect(before.traces[0].additions).toEqual([{ listId: 'A', votes: 73 }, { listId: 'C', votes: 27 }]);
    expect(after.traces[0].additions).toEqual([{ listId: 'A', votes: 74 }, { listId: 'C', votes: 26 }]);
    expect(afterVotes).toMatchObject({ bonusOnlyVotes: row.votes.bonusOnlyVotes });
  });
  it('includes candidate-free Other votes in the physical valid-vote denominator', () => {
    const base = reformBase();
    if (base.input.renewal.kind !== 'joint') throw new Error();
    const c = base.input.renewal.camera, row = c.specialVotes.find(r => r.collegeId === 'T0')!;
    if (row.votes.kind !== 'attributed') throw new Error();
    c.lists.push({ id: OTHER_LIST_ID, name: OTHER_LIST_NAME, kind: 'other', coalitionId: null, protectedMinority: null });
    c.otherListCoverage = [{ collegeId: 'T0', listId: OTHER_LIST_ID }];
    row.votes.listVotes.push({ listId: OTHER_LIST_ID, votes: 20 });
    expect(specialBallotTotal(c, 'T0', row.votes)).toBe(100020);
  });
  it('can change a joint bonus and many national seats without regenerating candidates', () => {
    const input = completeScrutinyFixture(42);
    const base = { algorithmId: REFORM, simulationId: input.simulationId, input } as const;
    const changed = reformVoteEffectAdapter.perturb(base, 'B', [{ chamber: 'camera', collegeId: 'P00', inputCode: 'P00', votes: 1000 }]);
    const before = runPoliticsSimulation(base), after = runPoliticsSimulation(changed);
    if (before.algorithmId !== REFORM || after.algorithmId !== REFORM) throw new Error();
    expect(before.result.bonus.status).toBe('awarded');
    expect(after.result.bonus.status).toBe('not-awarded');
    if (input.renewal.kind !== 'joint' || changed.input.renewal.kind !== 'joint') throw new Error();
    expect(changed.input.renewal.senato).toEqual(input.renewal.senato);
    expect(after.result.seats.filter(s => s.status === 'filled' && s.entitlement.chamber === 'senato' && s.entitlement.subject.id === 'A').length)
      .not.toBe(before.result.seats.filter(s => s.status === 'filled' && s.entitlement.chamber === 'senato' && s.entitlement.subject.id === 'A').length);
    expect(after.result.seats.filter(s => s.status === 'filled' && s.entitlement.subject.id === 'A').length)
      .not.toBe(before.result.seats.filter(s => s.status === 'filled' && s.entitlement.subject.id === 'A').length);
    expect(changed.input.candidates).toEqual(base.input.candidates);
  });
});

async function rosatellumBase() {
  const { scenario, domain, catalogue } = voteEffectFixture(ROSATELLUM);
  const snapshot = await createVoteEffectSnapshot(scenario, domain, 5);
  const analysis = await createVoteEffectRequest(snapshot, catalogue, { id: 'ros', owner: 'browser',
    destinations: catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location) });
  const base: Extract<PoliticsSimulationRequest, { algorithmId: typeof ROSATELLUM }> = {
    algorithmId: ROSATELLUM, simulationId: 1, chambers: (['camera', 'senato'] as const).map(chamber => ({
      context: { ramo: chamber, totale_seggi: 6, totali_pluri: [{ CIRCOSCRIZIONE: 'C', COLLEGIOPLURINOMINALE: '01', SEGGI: 4 }],
        liste_naz: [{ LISTA: 'a', COALIZIONE: 'coalition:A', MINORANZA: false }, { LISTA: 'b', COALIZIONE: 'list:b', MINORANZA: false }] },
      input: { candidati_pluri: [],
        candidati_uni: ['U1', 'U2'].flatMap(uni => ['a', 'b'].map(id => ({ CIRCOSCRIZIONE: 'C', COLLEGIOPLURINOMINALE: '01',
          COLLEGIOUNINOMINALE: uni, CANDIDATO: `${chamber}-${uni}-${id}`, DATA_NASCITA: '1980-01-01', VOTI_CANDIDATO: id === 'a' ? 120 : 130 }))),
        liste_uni: ['U1', 'U2'].flatMap(uni => ['a', 'b'].map(id => ({ CIRCOSCRIZIONE: 'C', COLLEGIOPLURINOMINALE: '01',
          COLLEGIOUNINOMINALE: uni, CANDIDATO: `${chamber}-${uni}-${id}`, LISTA: id, MINORANZA: false, CAND_MINORANZA: false, VOTI_LISTA: 100 }))) },
    })) };
  const electorates = new Map(analysis.selection.destinations.flatMap(d => d.physical.map(p => [p.collegeId, { electors: 1000 }] as const)));
  return { analysis, base, electorates };
}

describe('Rosatellum paired perturbations', () => {
  it('adds h to each chamber and preserves candidate-only components and other lists', async () => {
    const { analysis, base, electorates } = await rosatellumBase(), before = structuredClone(base);
    expect(voteEffectBallotCounts(analysis, base, electorates).map(c => c.validVotes)).toEqual([250, 250, 250, 250]);
    const changed = perturbVoteEffectInput(analysis, base, 'a', 10, electorates);
    if (changed.algorithmId !== ROSATELLUM) throw new Error();
    for (const c of changed.chambers) {
      expect(c.input.liste_uni.filter(r => r.LISTA === 'a').map(r => r.VOTI_LISTA)).toEqual([105, 105]);
      expect(c.input.candidati_uni.filter(r => r.CANDIDATO.endsWith('-a')).map(r => r.VOTI_CANDIDATO)).toEqual([125, 125]);
      expect(c.input.liste_uni.filter(r => r.LISTA === 'b').map(r => r.VOTI_LISTA)).toEqual([100, 100]);
    }
    expect(base).toEqual(before);
    expect(perturbVoteEffectInput(analysis, base, 'a', 0)).toEqual(base);
    expect(perturbVoteEffectInput(analysis, base, 'a', 0)).not.toBe(base);
    expect(() => perturbVoteEffectInput(analysis, base, 'a', 1)).toThrow('electorate');
    expect(() => perturbVoteEffectInput(analysis, base, 'b', 1, electorates)).toThrow('alternative');
    expect(() => perturbVoteEffectInput(analysis, base, 'a', 20, electorates)).toThrow('power of ten');
    expect(() => perturbVoteEffectInput(analysis, { ...base, simulationId: 6 }, 'a', 1, electorates)).toThrow('simulation');
  });
  it('restarts each alternative from the original input rather than accumulating votes', async () => {
    const { analysis, base, electorates } = await rosatellumBase();
    expect(perturbVoteEffectInput(analysis, base, 'a', 10, electorates))
      .toEqual(perturbVoteEffectInput(analysis, base, 'a', 10, electorates));
  });
});
