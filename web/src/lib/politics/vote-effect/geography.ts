import { chambers, REFORM, ROSATELLUM, type Chamber, type Location, type PoliticsScenario } from '../scenario/schema';
import { effectiveFilings, renewed } from '../scenario/effective';
import { locationKey } from '../scenario/validation';
import type { SeatTableBundle } from '../reform-2026/endowments';
import type { SourceGeography } from '../reform-2026/vote-share/source-types';
import type { RosatellumSeats } from '../execution/rosatellum';
import { freezeContract, requireCount, voteEffectError } from './contract';
import type { VoteEffectCatalogue, VoteEffectDestination, VoteEffectMode, VoteEffectSelection } from './types';

export type VoteEffectGeographyAssets =
  | { readonly law: typeof REFORM; readonly seats: SeatTableBundle }
  | { readonly law: typeof ROSATELLUM; readonly seats: RosatellumSeats };

function requireCatalogue(s: PoliticsScenario, catalogue: VoteEffectCatalogue) {
  const pin = s.data.lawAssets[s.selection.scrutiny.id];
  if (catalogue.law !== s.selection.scrutiny.id || catalogue.geographyVersion !== pin.geography.version || catalogue.seatsVersion !== pin.seats.version)
    voteEffectError('GEOGRAPHY_MISMATCH', 'Destinations must use the active scenario law and pinned geography/seats');
}

/** Uses the exact decoded assets validated by preparation. This is a projection,
 * not a replacement for the existing law/data validators or checksum reader. */
export function buildVoteEffectCatalogue(s: PoliticsScenario, source: SourceGeography,
  assets: VoteEffectGeographyAssets): VoteEffectCatalogue {
  const law = s.selection.scrutiny.id, pin = s.data.lawAssets[law];
  if (assets.law !== law || source.version !== pin.geography.version || assets.seats.version !== pin.seats.version)
    voteEffectError('GEOGRAPHY_MISMATCH', 'Law, geography and seat versions must match the scenario pins');
  const location = (chamber: Chamber, level: Location['level'], code: string): Location =>
    ({ law, geographyVersion: source.version, chamber, level, code });
  const destinations: Omit<VoteEffectDestination, 'municipalities'>[] = [];
  if (assets.law === REFORM) {
    const seats = assets.seats;
    if (seats.geography.version !== source.version) voteEffectError('GEOGRAPHY_MISMATCH', 'Reform seat geography differs from the physical geography');
    for (const grid of seats.chambers) for (const college of grid.colleges) {
      const filingLocation = location(grid.chamber, 'college', college.id);
      const physical = college.kind === 'taa-proportional'
        ? grid.colleges.filter(p => p.kind === 'special-uninominal' && p.territoryId === college.territoryId)
        : [college];
      const localSeats = requireCount(college.seatsWithoutBonus, 'College seats without bonus');
      // These are scaling basins, never inferred entitlements. In particular
      // the derived TAA view is not a second set of physical ballots.
      const territorySeats = grid.colleges.filter(c => c.territoryId === college.territoryId)
        .reduce((n, c) => n + requireCount(c.seatsWithoutBonus, 'Territory seats'), 0);
      const reference = localSeats > 0
        ? { scope: 'college' as const, code: college.id, seats: localSeats }
        : { scope: 'territory' as const, code: college.territoryId, seats: territorySeats };
      destinations.push({ location: filingLocation,
        name: seats.geography.colleges.find(c => c.chamber === grid.chamber && c.id === college.id)?.name ?? college.id,
        physical: physical.map(p => ({ collegeId: p.id, inputCode: p.id,
          filingLocation: location(grid.chamber, 'college', p.id) })), seatReference: reference });
    }
  } else {
    const seats = assets.seats;
    if (seats.geographyVersion !== source.version) voteEffectError('GEOGRAPHY_MISMATCH', 'Rosatellum seat geography differs from physical geography');
    for (const grid of seats.chambers) {
      const ballots = seats.ballots.filter(b => b.chamber === grid.chamber);
      for (const college of grid.plurinominal.filter(c => c.PLURI_COD !== null)) {
        const code = String(college.PLURI_COD), loc = location(grid.chamber, 'plurinominal', code);
        const physical = ballots.filter(b => b.plurinominal === code && b.constituency === String(college.CIRC_COD));
        const count = requireCount(college.SEGGI_PLURI, 'Proportional seats') + physical.length;
        const constituency = String(college.CIRC_COD);
        const basin = grid.uninominal.filter(u => String(u.CIRC_COD) === constituency).length + grid.plurinominal
          .filter(p => String(p.CIRC_COD) === constituency).reduce((n, p) => n + requireCount(p.SEGGI_PLURI, 'Constituency seats'), 0);
        destinations.push({ location: loc, name: college.PLURI_DEN ?? code,
          physical: physical.map(b => ({ collegeId: b.id, inputCode: b.uninominal, filingLocation: loc })),
          seatReference: count > 0 ? { scope: 'college', code, seats: count }
            : { scope: 'constituency', code: constituency, seats: basin } });
      }
      // DPR 361/1957 / D.Lgs. 533/1993: statutory uni-only ballots (VdA,
      // Senate TAA) have no proportional filing. Preserve that null crosswalk.
      for (const b of ballots.filter(b => b.plurinominal === null)) {
        const loc = location(grid.chamber, 'uninominal', b.uninominal);
        destinations.push({ location: loc,
          name: grid.uninominal.find(u => String(u.UNI_COD) === b.uninominal)?.UNI_DEN ?? b.uninominal,
          physical: [{ collegeId: b.id, inputCode: b.uninominal, filingLocation: loc }],
          seatReference: { scope: 'college', code: b.uninominal, seats: 1 } });
      }
    }
  }
  const keys = new Set<string>();
  for (const destination of destinations) {
    const key = locationKey(destination.location);
    if (keys.has(key) || !destination.physical.length) voteEffectError('INVALID_GEOGRAPHY', 'Duplicate destination or missing physical ballots');
    keys.add(key);
    requireCount(destination.seatReference.seats, 'Positive legal scaling basin', 1);
    const physicalIds = new Set<string>();
    for (const p of destination.physical) {
      const matches = source.colleges.filter(c => c.id === p.collegeId && c.chamber === destination.location.chamber && c.kind !== 'taa-proportional');
      if (physicalIds.has(p.collegeId) || matches.length !== 1)
        voteEffectError('INVALID_GEOGRAPHY', `Missing/duplicate physical college ${p.collegeId}`);
      physicalIds.add(p.collegeId);
    }
  }
  const footprints = new Map<string, Set<string>>();
  for (const cell of source.cells) if (cell.population > 0) {
    const key = JSON.stringify([cell.chamber, cell.collegeId]), municipalities = footprints.get(key) ?? new Set<string>();
    municipalities.add(cell.municipality); footprints.set(key, municipalities);
  }
  const projected = destinations.map(d => {
    const parts = d.physical.map(p => footprints.get(JSON.stringify([d.location.chamber, p.collegeId])));
    if (parts.some(p => !p?.size)) voteEffectError('INVALID_GEOGRAPHY', 'Physical ballot lacks municipal evidence');
    return { ...d, municipalities: [...new Set(parts.flatMap(p => [...p!]))].sort() };
  });
  return freezeContract({ law, geographyVersion: source.version, seatsVersion: assets.seats.version,
    destinations: structuredClone(projected.sort((a, b) => locationKey(a.location) < locationKey(b.location) ? -1 : locationKey(a.location) > locationKey(b.location) ? 1 : 0)) });
}

export function selectVoteEffectDestinations(s: PoliticsScenario, catalogue: VoteEffectCatalogue,
  locations: readonly Location[], mode: VoteEffectMode = s.renewal): VoteEffectSelection {
  requireCatalogue(s, catalogue);
  const selectedChambers = mode === 'joint' ? chambers : [mode];
  if (selectedChambers.some(ch => !renewed(s, ch)) || locations.length !== selectedChambers.length)
    voteEffectError('INVALID_SELECTION', 'Select exactly one destination per perturbed, renewed chamber');
  const destinations = selectedChambers.map(ch => {
    const selected = locations.filter(l => l.chamber === ch);
    const destination = selected.length === 1 && catalogue.destinations.find(d => locationKey(d.location) === locationKey(selected[0]));
    if (!destination) voteEffectError('INVALID_SELECTION', `Unknown or ambiguous ${ch} destination`);
    return destination;
  });
  if (mode === 'joint' && !destinations[0].municipalities.some(m => destinations[1].municipalities.includes(m)))
    voteEffectError('INVALID_SELECTION', 'Joint destinations have no common municipal geography');
  const alternatives = s.subjects.lists.map(list => {
    if (list.kind === 'other') return { listId: list.id, issues: [{ reason: 'aggregate-other' as const, chamber: null }] };
    const filings = new Set(effectiveFilings(s, catalogue.law, list.id).map(locationKey));
    return { listId: list.id, issues: destinations.flatMap(d => {
      const count = d.physical.filter(p => filings.has(locationKey(p.filingLocation))).length;
      return count === d.physical.length ? [] : [{ chamber: d.location.chamber,
        reason: count === 0 ? 'not-filed' as const : 'partial-filing' as const }];
    }) };
  });
  return freezeContract(structuredClone({ mode, destinations, alternatives }));
}

/** Auto-fill only when every municipality in the anchor has a single opposite
 * destination and it is the same one throughout. Shared-looking unit IDs are
 * not an explicit cross-chamber submunicipal overlay in SourceGeography. */
export function voteEffectCounterparts(catalogue: VoteEffectCatalogue, anchor: Location) {
  const origin = catalogue.destinations.find(d => locationKey(d.location) === locationKey(anchor));
  if (!origin) voteEffectError('INVALID_SELECTION', 'Unknown anchor destination');
  const opposite = anchor.chamber === 'camera' ? 'senato' : 'camera';
  const candidates = catalogue.destinations.filter(d => d.location.chamber === opposite);
  const possible = new Map<string, VoteEffectDestination>();
  let certified = true;
  for (const municipality of origin.municipalities) {
    const found = candidates.filter(d => d.municipalities.includes(municipality));
    if (found.length !== 1) certified = false;
    for (const destination of found) possible.set(locationKey(destination.location), destination);
  }
  const result = [...possible.values()];
  return freezeContract(structuredClone({ candidates: result,
    suggested: certified && result.length === 1 ? result[0].location : null }));
}
