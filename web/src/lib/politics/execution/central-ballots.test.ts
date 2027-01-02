import { describe, expect, it, vi } from 'vitest';
import { commonPoliticsFixture } from '../../../../tests/fixtures/common-politics-input';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { preparePoliticsExecution } from './prepare';
import { politicsCentralBallots } from './central-ballots';
import * as random from '../reform-2026/vote-share/forecast-random';

describe('shared deterministic central vote surface', () => {
  it.each([[REFORM, 'M01'], [REFORM, 'M02'], [ROSATELLUM, 'M01'], [ROSATELLUM, 'M02']] as const)(
    '%s/%s estimates physical counts without forecast draws or changing subsequent simulations', async (law, model) => {
      const fixture = await commonPoliticsFixture(law, model);
      const prepared = await preparePoliticsExecution(fixture.scenario, fixture.readers);
      const before = prepared.generate(1);
      let draws = 0;
      const original = random.forecastRandom;
      const independent = random.independentForecastRandom;
      const countDraws = (rng: random.ForecastRandom): random.ForecastRandom => ({
        uniform: () => { draws++; return rng.uniform(); }, normal: () => { draws++; return rng.normal(); }, integer: n => { draws++; return rng.integer(n); }
      });
      const spy = vi.spyOn(random, 'forecastRandom').mockImplementation((...args) => countDraws(original(...args)));
      const independentSpy = vi.spyOn(random, 'independentForecastRandom').mockImplementation((...args) => countDraws(independent(...args)));
      try {
        const central = politicsCentralBallots(prepared.computeInputs);
        expect(central.length).toBeGreaterThan(0);
        expect(politicsCentralBallots(prepared.computeInputs)).toEqual(central);
        expect(draws).toBe(0);
        for (const row of central) {
          expect(row.validVotes).toBeGreaterThanOrEqual(0); expect(row.validVotes).toBeLessThanOrEqual(row.electors + 1e-7);
          expect(prepared.analysisContext.geography.colleges.find(c => c.id === row.collegeId)?.kind).not.toBe('taa-proportional');
        }
        expect(prepared.generate(1)).toEqual(before);
      } finally { spy.mockRestore(); independentSpy.mockRestore(); }
    }, 60_000);

  it('uses supplied physical ballot composition without double-counting candidate totals or TAA', async () => {
    const fixture = await commonPoliticsFixture(REFORM, 'M01');
    const prepared = await preparePoliticsExecution(fixture.scenario, fixture.readers), inputs = prepared.computeInputs;
    if (inputs.legal.id !== REFORM) throw new Error('Expected reform fixture');
    const baseline = politicsCentralBallots(inputs), ordinary = baseline.find(c => c.chamber === 'camera')!;
    inputs.legal.settings.suppliedVotes = [{ chamber: ordinary.chamber, collegeId: ordinary.collegeId,
      votes: { kind: 'components', directListVotes: [{ listId: 'a', votes: 100 }], bonusOnlyVotes: [{ subject: { kind: 'list', id: 'a' }, votes: 7 }], provenance: { kind: 'supplied', reference: 'central preview test' } } }];
    expect(politicsCentralBallots(inputs).find(c => c.collegeId === ordinary.collegeId)?.validVotes).toBe(107);
    inputs.legal.settings.suppliedVotes[0].votes = { kind: 'components', directListVotes: [{ listId: 'a', votes: 100 }],
      candidateOnlyVotes: [{ candidateId: 'candidate', votes: 7 }], candidateTotals: [{ candidateId: 'candidate', votes: 107 }], provenance: { kind: 'supplied', reference: 'central special test' } };
    expect(politicsCentralBallots(inputs).find(c => c.collegeId === ordinary.collegeId)?.validVotes).toBe(107);
  });
});
