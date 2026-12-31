import type { ChamberInput, ListVotes, OrdinaryVotes, SpecialVotes } from './input';
import { sumVoteCounts } from './figures';
import { otherListsInCollege } from './other-list';

/** Direct counts in components, already-attributed counts otherwise. */
export function reformListVoteRows(votes: OrdinaryVotes | SpecialVotes): readonly ListVotes[] {
  return votes.kind === 'components' ? votes.directListVotes : votes.listVotes;
}

export function ordinaryBallotTotal(votes: OrdinaryVotes): number {
  return sumVoteCounts([...reformListVoteRows(votes).map(l => l.votes),
    ...(votes.kind === 'components' ? votes.bonusOnlyVotes.map(r => r.votes) : [])]);
}

export function specialBallotTotal(chamber: ChamberInput, collegeId: string, votes: SpecialVotes): number {
  // C92/C93-sexies; S20/S21: candidate totals partition valid ballots.
  // Candidate-free Other votes are the only additional disjoint contribution.
  const other = new Set(otherListsInCollege(chamber, collegeId));
  return sumVoteCounts([...votes.candidateTotals.map(c => c.votes),
    ...reformListVoteRows(votes).filter(l => other.has(l.listId)).map(l => l.votes)]);
}

/** C93-sexies(3)-(4): TAA list preferences accompany the SAME physical ballots.
 * The ordinary TAA row is a compatibility view, not an additional electorate. */
export function taaPhysicalListVotes(chamber: Pick<ChamberInput, 'colleges' | 'specialVotes'>,
  collegeId: string, listIds: readonly string[]): readonly ListVotes[] {
  const college = chamber.colleges.find(c => c.id === collegeId && c.kind === 'taa-proportional');
  if (!college) throw new RangeError('Expected a TAA proportional view');
  const physical = new Set(chamber.colleges.filter(c => c.kind === 'special-uninominal' && c.territoryId === college.territoryId).map(c => c.id));
  return listIds.map(listId => ({ listId, votes: sumVoteCounts(chamber.specialVotes.filter(r => physical.has(r.collegeId))
    .flatMap(r => reformListVoteRows(r.votes).filter(l => l.listId === listId).map(l => l.votes))) }));
}
