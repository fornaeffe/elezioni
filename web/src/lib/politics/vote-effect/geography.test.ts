import { describe, expect, it } from 'vitest';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { buildVoteEffectCatalogue, selectVoteEffectDestinations, voteEffectCounterparts } from './geography';
import { voteEffectFixture } from './vote-effect.fixture';

describe('vote-effect legal destinations', () => {
  it.each([REFORM, ROSATELLUM] as const)('keeps equal-looking chamber codes separate for %s', law => {
    const { scenario, catalogue } = voteEffectFixture(law);
    const locations = catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location);
    const selected = selectVoteEffectDestinations(scenario, catalogue, locations);
    expect(selected.destinations.map(d => d.location.chamber)).toEqual(['camera', 'senato']);
    expect(selected.alternatives).toEqual([{ listId: 'a', issues: [] },
      { listId: 'b', issues: [{ reason: 'not-filed', chamber: 'senato' }] }]);
    expect(() => selectVoteEffectDestinations(scenario, catalogue, [locations[0], locations[0]])).toThrow('ambiguous');
    expect(() => selectVoteEffectDestinations(scenario, catalogue, locations.map(l => ({ ...l, geographyVersion: 'newer' })))).toThrow('destination');
  });
  it('defaults to the single renewed chamber and respects effective coalition scope', () => {
    const { scenario, catalogue } = voteEffectFixture();
    scenario.renewal = 'senato';
    const locations = catalogue.destinations.filter(d => d.location.chamber === 'senato' && d.location.code === '01').map(d => d.location);
    expect(selectVoteEffectDestinations(scenario, catalogue, locations).mode).toBe('senato');
    expect(() => selectVoteEffectDestinations(scenario, catalogue, locations, 'joint')).toThrow('renewed');
    scenario.subjects.coalitions[0].chambers = ['camera'];
    expect(selectVoteEffectDestinations(scenario, catalogue, locations).alternatives[0].issues[0].reason).toBe('not-filed');
  });
  it('rejects a joint intervention in geographically unrelated destinations', () => {
    const { scenario, catalogue } = voteEffectFixture();
    const locations = catalogue.destinations.filter(d => d.location.chamber === 'camera' && d.location.code === '01'
      || d.location.chamber === 'senato' && d.location.code === '02').map(d => d.location);
    expect(() => selectVoteEffectDestinations(scenario, catalogue, locations)).toThrow('common municipal geography');
  });
  it('projects a derived TAA destination onto physical special ballots and certifies partial filings', () => {
    const { scenario, catalogue } = voteEffectFixture();
    const taa = catalogue.destinations.find(d => d.location.code === 'P')!;
    expect(taa.physical.map(p => p.collegeId)).toEqual(['U1', 'U2']);
    expect(taa.seatReference).toEqual({ scope: 'college', code: 'P', seats: 2 });
    scenario.lawSettings[REFORM].filings[0].locations = scenario.lawSettings[REFORM].filings[0].locations.filter(l => l.code !== 'U2');
    const selection = selectVoteEffectDestinations(scenario, catalogue, [taa.location], 'camera');
    expect(selection.alternatives[0].issues).toEqual([{ reason: 'partial-filing', chamber: 'camera' }]);
  });
  it('keeps plurinominal physical crosswalks and statutory uni-only filings', () => {
    const { catalogue } = voteEffectFixture(ROSATELLUM);
    const pluri = catalogue.destinations.find(d => d.location.chamber === 'camera' && d.location.code === '01')!;
    expect(pluri.physical.map(p => p.inputCode)).toEqual(['U1', 'U2']);
    expect(pluri.physical.every(p => p.filingLocation.level === 'plurinominal')).toBe(true);
    expect(pluri.seatReference.seats).toBe(6); // Four PR plus two uni, not observed winners.
    const special = catalogue.destinations.find(d => d.location.chamber === 'senato' && d.location.code === 'V')!;
    expect(special.location.level).toBe('uninominal');
    expect(special.physical[0].filingLocation).toEqual(special.location);
    expect(special.seatReference.seats).toBe(1);
  });
  it('uses a legal parent basin for a college without an autonomous seat allocation', () => {
    const { scenario, geography, seats } = voteEffectFixture();
    if ('kind' in seats) throw new Error('Expected reform fixture');
    const changed = { ...seats, chambers: seats.chambers.map(c => c.chamber !== 'senato' ? c :
      { ...c, colleges: c.colleges.map(p => p.id !== '01' ? p : { ...p, seatsWithoutBonus: 0, seatsWithBonus: 0 }) }) };
    const catalogue = buildVoteEffectCatalogue(scenario, geography, { law: REFORM, seats: changed });
    expect(catalogue.destinations.find(d => d.location.chamber === 'senato' && d.location.code === '01')!.seatReference)
      .toEqual({ scope: 'territory', code: 'S', seats: 2 });
    expect(() => buildVoteEffectCatalogue(scenario, { ...geography, version: 'wrong' }, { law: REFORM, seats })).toThrow('match');
  });
  it('does not make the aggregate Other category an individual voting option', () => {
    const { scenario, catalogue } = voteEffectFixture();
    scenario.subjects.lists.push({ ...scenario.subjects.lists[1], id: 'other', kind: 'other' });
    const locations = catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location);
    expect(selectVoteEffectDestinations(scenario, catalogue, locations).alternatives[2].issues)
      .toEqual([{ reason: 'aggregate-other', chamber: null }]);
  });
  it('auto-fills only a geographically certified unique counterpart', () => {
    const { scenario, catalogue, geography, seats } = voteEffectFixture();
    if ('kind' in seats) throw new Error('Expected reform fixture');
    const rebuild = () => buildVoteEffectCatalogue(scenario, geography, { law: REFORM, seats });
    const anchor = catalogue.destinations.find(d => d.location.chamber === 'camera' && d.location.code === '01')!.location;
    expect(voteEffectCounterparts(catalogue, anchor).suggested?.code).toBe('01');
    geography.cells.find(c => c.chamber === 'senato' && c.collegeId === '02')!.municipality = 'm1';
    const ambiguous = voteEffectCounterparts(rebuild(), anchor);
    expect(ambiguous.candidates).toHaveLength(2);
    expect(ambiguous.suggested).toBeNull();
    // Equal-looking physical-unit IDs are not an explicit paired overlay.
    geography.cells = geography.cells.map(c => c.chamber === 'camera' && c.collegeId === 'U1' ? { ...c, municipality: 'm1', unitId: 'part2', population: 50 }
      : c.chamber === 'camera' && c.collegeId === '01' || c.chamber === 'senato' && c.collegeId === '01'
        ? { ...c, unitId: 'part1', population: 50 }
        : c.chamber === 'senato' && c.collegeId === '02' ? { ...c, unitId: 'part2', population: 50 } : c);
    expect(voteEffectCounterparts(rebuild(), anchor).suggested).toBeNull();
  });
});
