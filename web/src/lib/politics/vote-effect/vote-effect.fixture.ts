import { fixture, location } from '../scenario/scenario.fixture';
import { requiredAssets } from '../scenario/dependencies';
import { REFORM, ROSATELLUM, chambers, type Chamber, type GeneratorId, type LawId, type PoliticsScenario } from '../scenario/schema';
import { locationKey, type DomainContext } from '../scenario/validation';
import type { SourceGeography } from '../reform-2026/vote-share/source-types';
import type { SeatTableBundle } from '../reform-2026/endowments';
import type { RosatellumSeats } from '../execution/rosatellum';
import { buildVoteEffectCatalogue } from './geography';

type Mutable<T> = T extends object ? { -readonly [K in keyof T]: Mutable<T[K]> } : T;

/** Small projections of already-decoded geography, not a full legal scrutiny
 * fixture or production seat decree. No generated national bundle is needed. */
export function voteEffectFixture(law: LawId = REFORM, generator: GeneratorId = 'M02') {
  const original = fixture();
  const scenario = structuredClone(original.scenario) as Mutable<PoliticsScenario>;
  scenario.selection.scrutiny.id = law;
  scenario.selection.generatorsByLaw[law] = { id: generator, version: generator === 'M01' ? '2.0.0' : '3.0.0' };
  scenario.subjects.coalitions[0].chambers = [...chambers];
  const version = scenario.data.lawAssets[law].geography.version;
  const loc = (ch: Chamber, code: string, level = law === REFORM ? 'college' as const : 'plurinominal' as const) =>
    ({ ...location(law, ch, level), code });
  const geography: SourceGeography = { version, censusDate: '2021-10-09',
    targets: ['m1', 'm2', 'm3', 'm4'].map(code => ({ code, name: code, region: '01', province: '001', population: 100 })),
    colleges: [], cells: [] };
  let seats: SeatTableBundle | RosatellumSeats;
  let catalogue;
  if (law === REFORM) {
    const colleges = [
      { chamber: 'camera' as const, id: '01', territoryId: 'C', kind: 'ordinary' as const, seatsWithoutBonus: 6, seatsWithBonus: 5 },
      { chamber: 'camera' as const, id: 'U1', territoryId: 'TAA', kind: 'special-uninominal' as const, seatsWithoutBonus: 1, seatsWithBonus: 1 },
      { chamber: 'camera' as const, id: 'U2', territoryId: 'TAA', kind: 'special-uninominal' as const, seatsWithoutBonus: 1, seatsWithBonus: 1 },
      { chamber: 'camera' as const, id: 'P', territoryId: 'TAA', kind: 'taa-proportional' as const, seatsWithoutBonus: 2, seatsWithBonus: 2 },
      { chamber: 'senato' as const, id: '01', territoryId: 'S', kind: 'ordinary' as const, seatsWithoutBonus: 3, seatsWithBonus: 2 },
      { chamber: 'senato' as const, id: '02', territoryId: 'S', kind: 'ordinary' as const, seatsWithoutBonus: 2, seatsWithBonus: 2 },
    ];
    geography.colleges = colleges.filter(c => c.kind !== 'taa-proportional');
    geography.cells = colleges.filter(c => c.kind !== 'taa-proportional').map((c, i) => ({
      chamber: c.chamber, collegeId: c.id, unitId: `${c.chamber}-${c.id}`,
      municipality: c.chamber === 'camera' ? `m${i + 1}` : c.id === '01' ? 'm1' : 'm4', population: 100 }));
    const bundle: SeatTableBundle = { schemaVersion: 1, version: scenario.data.lawAssets[law].seats.version,
      method: 'official-decree', seed: null, traces: [], draws: [], warnings: [],
      geography: { schemaVersion: 1, version, censusDate: '2021-10-09', censusReference: 'constructed', sourceManifest: 'constructed',
        sourceHashes: [], population: 400, municipalityCount: 4, regions: [], territories: [], notices: [], populationReconciliations: [],
        colleges: colleges.map(c => ({ ...c, name: c.id, population: 100, provinceId: null })) },
      chambers: chambers.map(chamber => ({ chamber, regions: [], territories: [],
        colleges: colleges.filter(c => c.chamber === chamber),
        seatTable: { kind: 'official-decree' as const, reference: 'constructed', version: scenario.data.lawAssets[law].seats.version } })) };
    seats = bundle;
    catalogue = buildVoteEffectCatalogue(scenario, geography, { law, seats: bundle });
  } else {
    const bundle: RosatellumSeats = { schemaVersion: 1, kind: 'rosatellum-seats',
      version: scenario.data.lawAssets[law].seats.version, geographyVersion: version,
      ballots: chambers.flatMap(chamber => [
        { id: `${chamber}-U1`, chamber, uninominal: 'U1', constituency: 'C', regionId: '01', plurinominal: '01' },
        { id: `${chamber}-U2`, chamber, uninominal: 'U2', constituency: 'C', regionId: '01', plurinominal: '01' },
        { id: `${chamber}-V`, chamber, uninominal: 'V', constituency: 'VdA', regionId: '02', plurinominal: null },
      ]), chambers: chambers.map(chamber => ({ chamber, totalSeats: 7,
        uninominal: [
          { CIRC_COD: 'C', PLURI_COD: '01', UNI_COD: 'U1' }, { CIRC_COD: 'C', PLURI_COD: '01', UNI_COD: 'U2' },
          { CIRC_COD: 'VdA', PLURI_COD: null, UNI_COD: 'V' },
        ], plurinominal: [
          { CIRC_COD: 'C', PLURI_COD: '01', SEGGI_PLURI: 4, MAX_CANDIDATI: 4 },
          { CIRC_COD: 'VdA', PLURI_COD: null, SEGGI_PLURI: 0, MAX_CANDIDATI: 0 },
        ] })) };
    geography.colleges = bundle.ballots.map(b => ({ id: b.id, chamber: b.chamber, kind: 'uninominal', territoryId: b.constituency }));
    geography.cells = bundle.ballots.map(b => ({ chamber: b.chamber, collegeId: b.id, unitId: b.uninominal,
      municipality: b.uninominal === 'U1' ? 'm1' : b.uninominal === 'U2' ? 'm2' : 'm3', population: 100 }));
    seats = bundle;
    catalogue = buildVoteEffectCatalogue(scenario, geography, { law, seats: bundle });
  }
  const filings = catalogue.destinations.flatMap(d => d.physical.map(p => p.filingLocation));
  const uniqueFilings = [...new Map(filings.map(l => [locationKey(l), l])).values()];
  scenario.lawSettings[law].filings = [
    { listId: 'a', locations: structuredClone(uniqueFilings) },
    { listId: 'b', locations: [loc('camera', '01')] },
  ];
  const domain: DomainContext = { ...original.context,
    locations: [...new Map([...original.context.locations, ...uniqueFilings, ...catalogue.destinations.map(d => d.location)]
      .map(l => [locationKey(l), l])).values()],
    availableAssets: [...new Map([...original.context.availableAssets, ...requiredAssets(scenario)].map(a => [a.id, a])).values()] };
  return { scenario, domain, geography, catalogue, seats };
}
