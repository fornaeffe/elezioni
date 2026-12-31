import { REFORM } from '../scenario/schema';
import type { ChamberInput, OrdinaryVotes, Preferences, SpecialVotes } from '../reform-2026/input';
import { ordinaryBallotTotal, reformListVoteRows, specialBallotTotal, taaPhysicalListVotes } from '../reform-2026/ballot-counts';
import { sumVoteCounts } from '../reform-2026/figures';
import { finalAffiliations } from '../reform-2026/result-series';
import { validateReformScrutinyInput } from '../reform-2026/validation';
import type { PoliticsSimulationRequest } from '../simulation-scrutiny';
import { requireCount, voteEffectError } from './contract';
import type { VoteEffectLawAdapter, VoteEffectOwnedSeat } from './adapter';

export const reformChambers = (request: Extract<PoliticsSimulationRequest, { algorithmId: typeof REFORM }>): readonly ChamberInput[] =>
  request.input.renewal.kind === 'joint' ? [request.input.renewal.camera, request.input.renewal.senato] : [request.input.renewal.chamber];

function addListVotes<T extends OrdinaryVotes | SpecialVotes>(votes: T, listId: string, addition: number): T {
  if (reformListVoteRows(votes).filter(l => l.listId === listId).length !== 1)
    voteEffectError('INVALID_INPUT', 'Target list must have exactly one vote row in each physical ballot');
  const rows = reformListVoteRows(votes).map(l => l.listId === listId ? { ...l, votes: sumVoteCounts([l.votes, addition]) } : l);
  return votes.kind === 'components' ? { ...votes, directListVotes: rows } : { ...votes, listVotes: rows };
}

function addBlankPreferences(preferences: Preferences, addition: number): Preferences {
  if (preferences.kind === 'missing' || preferences.validity.kind === 'adjudicated' || !addition) return preferences;
  const ballots = preferences.validity.ballots;
  const hasEmpty = ballots.some(b => b.candidateIds.length === 0);
  return { ...preferences, validity: { ...preferences.validity, ballots: hasEmpty
    ? ballots.map(b => b.candidateIds.length ? b : { ...b, count: sumVoteCounts([b.count, addition]) })
    : [...ballots, { candidateIds: [], count: addition }] } };
}

export const reformVoteEffectAdapter: VoteEffectLawAdapter<typeof REFORM> = {
  readBallots(request, selection) {
    const chambers = reformChambers(request);
    return selection.destinations.flatMap(d => {
      const chamber = chambers.find(c => c.chamber === d.location.chamber);
      if (!chamber) voteEffectError('INVALID_INPUT', 'Perturbed chamber is absent from the legal input');
      return d.physical.map(p => {
        const college = chamber.colleges.find(c => c.id === p.inputCode && c.kind !== 'taa-proportional');
        const special = chamber.specialVotes.find(r => r.collegeId === p.inputCode);
        const ordinary = chamber.ordinaryVotes.find(r => r.collegeId === p.inputCode);
        if (!college || (college.kind === 'special-uninominal' ? !special : !ordinary))
          voteEffectError('INVALID_INPUT', 'Selected physical ballot is missing');
        const row = college!.kind === 'special-uninominal' ? special! : ordinary!;
        if (row.electorate.electors === null) voteEffectError('MISSING_ELECTORATE', 'Physical electorate is required to add valid ballots');
        return { chamber: chamber.chamber, collegeId: p.collegeId,
          electors: requireCount(row.electorate.electors, 'Physical electorate'),
          validVotes: college!.kind === 'special-uninominal' ? specialBallotTotal(chamber, p.inputCode, special!.votes) : ordinaryBallotTotal(ordinary!.votes) };
      });
    });
  },
  perturb(request, listId, additions) {
    const changed = reformChambers(request).map(chamber => {
      const local = new Map(additions.filter(a => a.chamber === chamber.chamber).map(a => [a.inputCode, a.votes]));
      if (!local.size) return chamber;
      const specialVotes = chamber.specialVotes.map(row => {
        const addition = local.get(row.collegeId) ?? 0;
        if (!addition) return row;
        const linked = chamber.specialCandidatures.filter(c => c.collegeId === row.collegeId && c.linkedListIds.includes(listId));
        if (linked.length !== 1) voteEffectError('INVALID_INPUT', 'Target list must support exactly one special candidate');
        // C92/C93-sexies; S20/S21: a direct list ballot also votes for its
        // linked candidate. Candidate-only components themselves stay fixed.
        const votes = addListVotes(row.votes, listId, addition);
        return { ...row, votes: { ...votes, candidateTotals: votes.candidateTotals.map(c => c.candidateId === linked[0].candidateId
          ? { ...c, votes: sumVoteCounts([c.votes, addition]) } : c) } };
      });
      const preferenceAdditions = new Map(local);
      const ordinaryVotes = chamber.ordinaryVotes.map(row => {
        const college = chamber.colleges.find(c => c.id === row.collegeId)!;
        if (college.kind !== 'taa-proportional') {
          const addition = local.get(row.collegeId) ?? 0;
          return addition ? { ...row, votes: addListVotes(row.votes, listId, addition) } : row;
        }
        const before = taaPhysicalListVotes(chamber, college.id, [listId])[0].votes;
        const after = taaPhysicalListVotes({ colleges: chamber.colleges, specialVotes }, college.id, [listId])[0].votes;
        const addition = after - before;
        if (!addition) return row;
        preferenceAdditions.set(college.id, addition);
        // Preserve supplied compatibility offsets and representation. Only
        // the additional physical list ballots enter this derived view.
        return { ...row, votes: addListVotes(row.votes, listId, addition) };
      });
      const ordinarySlates = chamber.ordinarySlates.map(s => s.listId === listId
        ? { ...s, preferences: addBlankPreferences(s.preferences, preferenceAdditions.get(s.collegeId) ?? 0) } : s);
      return { ...chamber, ordinaryVotes, specialVotes, ordinarySlates };
    });
    const renewal = request.input.renewal.kind === 'joint'
      ? { kind: 'joint' as const, camera: changed.find(c => c.chamber === 'camera')!, senato: changed.find(c => c.chamber === 'senato')! }
      : { kind: 'single' as const, chamber: changed[0] };
    const checked = validateReformScrutinyInput({ ...request.input, renewal });
    if (!checked.valid) voteEffectError('INVALID_PERTURBATION', checked.issues.map(i => `${i.path}: ${i.message}`).join('; '));
    return { ...request, input: checked.input };
  },
  endowments(request) {
    return Object.fromEntries(reformChambers(request).map(c => [c.chamber, sumVoteCounts(c.colleges.map(p => p.seatsWithoutBonus))]));
  },
  ledger(request, result, chamberId, capacity) {
    const chamber = reformChambers(request).find(c => c.chamber === chamberId);
    if (!chamber) voteEffectError('INVALID_INPUT', 'Result chamber differs from the renewed input');
    const possible: VoteEffectOwnedSeat[] = [
      ...chamber.ordinarySlates.map(s => ({ unitId: `list:${s.listId}`, address: { kind: 'college' as const, code: s.collegeId } })),
      ...chamber.bonusSlates.flatMap(s => s.candidates.map(c => ({ unitId: `list:${c.affiliationListId}`,
        address: { kind: 'territory' as const, code: s.territoryId } }))),
      ...chamber.specialCandidatures.map(c => ({ unitId: c.affiliationListId === null ? 'unaffiliated' : `list:${c.affiliationListId}`,
        address: { kind: 'college' as const, code: c.collegeId } })),
    ];
    const seats = result?.result.seats.filter(s => s.entitlement.chamber === chamberId) ?? [];
    const affiliations = result ? finalAffiliations(request.input, result.result) : new Map<string, string | null>();
    const filled: VoteEffectOwnedSeat[] = seats.flatMap(s => s.status !== 'filled' ? [] : [{
      unitId: affiliations.get(s.seatId) === null ? 'unaffiliated' : `list:${affiliations.get(s.seatId)}`,
      address: { kind: s.electedAt.collegeId === null ? 'territory' : 'college', code: s.electedAt.collegeId ?? s.electedAt.territoryId },
    }]);
    const recovery = result?.result.chambers.find(c => c.chamber === chamberId)?.recovery;
    const unfilled = recovery && recovery.status !== 'non-computable' ? seats.filter(s => s.status === 'unfilled').length : 0;
    return { possible, filled, unknownSeats: requireCount(capacity - filled.length - unfilled, 'Unresolved or missing seat capacity') };
  },
};
