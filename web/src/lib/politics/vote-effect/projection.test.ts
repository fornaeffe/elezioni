import { describe, expect, it } from 'vitest';
import { commonPoliticsFixture } from '../../../../tests/fixtures/common-politics-input';
import { loadExecutionData } from '../execution/assets';
import { preparePoliticsExecution } from '../execution/prepare';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { runPoliticsSimulation } from '../simulation-scrutiny';
import { completeScrutinyFixture, coalitionScrutinyFixture } from '../reform-2026/scrutiny.fixture';
import { finalAffiliations } from '../reform-2026/result-series';
import { buildVoteEffectCatalogue, voteEffectCounterparts } from './geography';
import { createVoteEffectRequest, createVoteEffectSnapshot } from './snapshot';
import { perturbVoteEffectInput, voteEffectBallotCounts, voteEffectEndowments } from './perturbation';
import { createVoteEffectResultLayout, projectVoteEffectSeats, voteEffectDifferences } from './aggregation';
import { reformVoteEffectAdapter } from './reform';

describe('final elected-person projections', () => {
  it.each([REFORM, ROSATELLUM] as const)('uses the real common input and scrutiny for %s', async law => {
    // Two single-run checks, not a national acceptance campaign. M01 needs no fit.
    const f = await commonPoliticsFixture(law, 'M01');
    const data = await loadExecutionData(f.scenario, f.readers);
    const prepared = await preparePoliticsExecution(f.scenario, f.readers);
    const generated = prepared.generate(1), base = generated.request, before = structuredClone(base);
    const catalogue = 'kind' in data.seats
      ? buildVoteEffectCatalogue(f.scenario, data.geography, { law: ROSATELLUM, seats: data.seats })
      : buildVoteEffectCatalogue(f.scenario, data.geography, { law: REFORM, seats: data.seats });
    const camera = catalogue.destinations.find(d => d.location.chamber === 'camera' && d.location.level !== 'uninominal')!;
    const senate = voteEffectCounterparts(catalogue, camera.location).candidates[0];
    expect(senate).toBeDefined();
    const analysis = await createVoteEffectRequest(await createVoteEffectSnapshot(f.scenario, data.domain, 5), catalogue,
      { id: law, owner: 'browser', destinations: [camera.location, senate.location] });
    const list = analysis.selection.alternatives.find(a => !a.issues.length)!.listId;
    const counts = voteEffectBallotCounts(analysis, base, generated.votes.counts);
    expect(counts).toHaveLength(camera.physical.length + senate.physical.length);
    const changed = perturbVoteEffectInput(analysis, base, list, 1, generated.votes.counts);
    expect(base).toEqual(before);
    const original = runPoliticsSimulation(base), counter = runPoliticsSimulation(changed);
    expect(runPoliticsSimulation(perturbVoteEffectInput(analysis, base, list, 0))).toEqual(original);
    const layout = createVoteEffectResultLayout(analysis, voteEffectEndowments(base));
    const sample = projectVoteEffectSeats(analysis, layout, 1, base, original);
    const effects = voteEffectDifferences(layout, sample, projectVoteEffectSeats(analysis, layout, 1, changed, counter));
    expect(effects.every(b => b.lower <= b.upper && Number.isSafeInteger(b.lower) && Number.isSafeInteger(b.upper))).toBe(true);
    const national = layout.scopes.findIndex(s => s.id === 'national:total');
    const confirmed = layout.cells.reduce((n, c, i) => n + (c.scope === national ? sample.bounds[i].lower : 0), 0);
    const actualPeople = original.algorithmId === REFORM ? original.result.seats.filter(s => s.status === 'filled').length
      : original.chambers.reduce((n, c) => n + [...c.output.candidati_uni, ...c.output.candidati_pluri].filter(p => p.ELETTO).length, 0);
    expect(confirmed).toBe(actualPeople);
    for (const [scope, definition] of layout.scopes.entries()) if (definition.kind === 'local') {
      const target = definition.destination;
      const actual = original.algorithmId === REFORM ? original.result.seats.filter(s => s.status === 'filled' &&
        s.entitlement.chamber === target.location.chamber && s.electedAt.collegeId === target.location.code).length
        : original.chambers.filter(c => c.chamber === target.location.chamber).reduce((n, c) => n +
          c.output.candidati_pluri.filter(p => p.ELETTO && String(p.COLLEGIOPLURINOMINALE) === target.location.code).length +
          c.output.candidati_uni.filter(p => p.ELETTO && target.physical.some(b => b.inputCode === String(p.COLLEGIOUNINOMINALE))).length, 0);
      expect(layout.cells.reduce((n, c, i) => n + (c.scope === scope ? sample.bounds[i].lower : 0), 0)).toBe(actual);
    }
    const missing = projectVoteEffectSeats(analysis, layout, 2);
    expect(missing.bounds.every((b, i) => b.lower === 0 && b.upper === layout.cells[i].capacity)).toBe(true);
    expect(() => projectVoteEffectSeats(analysis, layout, 2, base, original)).toThrow('different simulation');
    if (original.algorithmId !== REFORM && base.algorithmId !== REFORM) {
      const source = base.chambers[0].input, output = original.chambers[0].output;
      const markElsewhere = structuredClone(original);
      const candidate = markElsewhere.chambers[0].output.candidati_pluri.find(p => !p.ELETTO);
      if (!candidate) throw new Error('Fixture needs an unelected candidature');
      candidate.ELETTO_QUI_O_ALTROVE = true;
      expect(projectVoteEffectSeats(analysis, layout, 1, base, markElsewhere)).toEqual(sample);
      const proportional = output.candidati_pluri.filter(c => c.ELETTO).length;
      expect(proportional).toBeLessThanOrEqual(source.candidati_pluri.length);
      // Quotas are deliberately irrelevant to the elected-person projection.
      const quotaOnly = structuredClone(original);
      quotaOnly.chambers[0].output.liste_pluri.forEach(r => { r.ELETTI += 7; });
      expect(projectVoteEffectSeats(analysis, layout, 1, base, quotaOnly)).toEqual(sample);
    }
  }, 30000);

  it('uses recovered affiliations/final addresses and distinguishes unresolved from exhausted seats', () => {
    const input = coalitionScrutinyFixture();
    const base = { algorithmId: REFORM, simulationId: input.simulationId, input } as const;
    const result = runPoliticsSimulation(base);
    if (result.algorithmId !== REFORM) throw new Error();
    const ledger = reformVoteEffectAdapter.ledger(base, result, 'camera', 392);
    expect(result.result.status).toBe('complete');
    expect(ledger.unknownSeats).toBe(0);
    const affiliations = finalAffiliations(input, result.result);
    const retainedBonus = result.result.seats.find(s => s.status === 'filled' && s.entitlement.chamber === 'camera' && s.category === 'bonus');
    if (!retainedBonus || retainedBonus.status !== 'filled') throw new Error();
    expect(retainedBonus.entitlement.listId).toBeNull();
    expect(ledger.filled.some(s => s.unitId === `list:${affiliations.get(retainedBonus.seatId)}`)).toBe(true);
    const recoveryInput = completeScrutinyFixture();
    if (recoveryInput.renewal.kind !== 'joint') throw new Error();
    const unavailableBonus = new Set(recoveryInput.renewal.camera.bonusSlates.find(s => s.subject.id === 'A')!.candidates.map(c => c.candidateId));
    for (const candidate of recoveryInput.candidates) if (unavailableBonus.has(candidate.id))
      candidate.availability = { kind: 'unavailable', reason: 'Declared after filing, before proclamation' };
    const recoveryBase = { algorithmId: REFORM, simulationId: recoveryInput.simulationId, input: recoveryInput } as const;
    const recoveryResult = runPoliticsSimulation(recoveryBase);
    if (recoveryResult.algorithmId !== REFORM) throw new Error();
    const recovered = recoveryResult.result.seats.find(s => s.status === 'filled' && s.entitlement.chamber === 'camera' && s.category === 'bonus' && s.electedAt.collegeId !== null);
    if (!recovered || recovered.status !== 'filled') throw new Error('Expected the complete fixture bonus recovery');
    const recoveryLedger = reformVoteEffectAdapter.ledger(recoveryBase, recoveryResult, 'camera', 392);
    expect(recoveryLedger.filled.some(s => s.address.kind === 'college' && s.address.code === recovered.electedAt.collegeId &&
      s.unitId === `list:${finalAffiliations(recoveryInput, recoveryResult.result).get(recovered.seatId)}`)).toBe(true);
    const person = result.result.seats.find(s => s.status === 'filled' && s.entitlement.chamber === 'camera')!;
    const incomplete = { ...result, result: { ...result.result, seats: result.result.seats.map(s => s.seatId !== person.seatId ? s : {
      seatId: s.seatId, category: s.category, entitlement: s.entitlement, status: 'unresolved' as const, reason: 'constructed missing final identity' }) } };
    const uncertain = reformVoteEffectAdapter.ledger(base, incomplete, 'camera', 392);
    expect(uncertain.filled).toHaveLength(391); expect(uncertain.unknownSeats).toBe(1);
    const vacant = { ...incomplete, result: { ...incomplete.result, seats: incomplete.result.seats.map(s => s.status !== 'unresolved' ? s : {
      ...s, status: 'unfilled' as const, reason: 'all permitted routes exhausted' }) } };
    expect(reformVoteEffectAdapter.ledger(base, vacant, 'camera', 392).unknownSeats).toBe(0);
  });

  it('preserves supplied missing preferences when adding direct ballots', () => {
    const input = completeScrutinyFixture();
    if (input.renewal.kind !== 'joint') throw new Error();
    const slate = input.renewal.camera.ordinarySlates.find(s => s.collegeId === 'P00' && s.listId === 'A')!;
    slate.preferences = { kind: 'missing', reason: 'Unknown preference returns' };
    const base = { algorithmId: REFORM, simulationId: input.simulationId, input } as const;
    const changed = reformVoteEffectAdapter.perturb(base, 'A', [{ chamber: 'camera', collegeId: 'P00', inputCode: 'P00', votes: 1 }]);
    if (changed.input.renewal.kind !== 'joint') throw new Error();
    expect(changed.input.renewal.camera.ordinarySlates.find(s => s.collegeId === 'P00' && s.listId === 'A')!.preferences).toEqual(slate.preferences);
  });
});
