import type { CentralBallotCounts } from '../generation/types';
import { requirePoliticsSimulationCount } from '../execution/simulation-limits';
import { ceilVoteEffectIncrement } from './planning';
import { voteEffectPolicy, type VoteEffectSelection } from './types';

/** Advisory only: neither Monte Carlo expectation nor a common capacity proof.
 * It deliberately cannot be passed to the planner as an observed simulation. */
export function centralVoteEffectIncrement(selection: VoteEffectSelection, ballots: readonly CentralBallotCounts[], requested: number) {
  requirePoliticsSimulationCount(requested);
  let validVotes = 0, seats = 0;
  const maxima: number[] = [];
  for (const d of selection.destinations) {
    let valid = 0, reserve = 0;
    for (const physical of d.physical) {
      const rows = ballots.filter(b => b.chamber === d.location.chamber && b.collegeId === physical.collegeId);
      if (rows.length !== 1) throw new Error('VOTE_EFFECT_MISSING_CENTRAL_BALLOT');
      const row = rows[0];
      if (!Number.isFinite(row.validVotes) || row.validVotes < 0 || !Number.isSafeInteger(row.electors) || row.electors < 0 || row.validVotes > row.electors + 1e-7)
        throw new Error('VOTE_EFFECT_INVALID_CENTRAL_BALLOT');
      valid += row.validVotes; reserve += Math.max(0, row.electors - row.validVotes);
    }
    validVotes += valid; seats += d.seatReference.seats;
    maxima.push(Math.floor(valid * voteEffectPolicy.maximumValidVoteShare.numerator / voteEffectPolicy.maximumValidVoteShare.denominator), Math.floor(reserve));
  }
  if (!selection.destinations.length || !(seats > 0)) throw new Error('VOTE_EFFECT_INVALID_CENTRAL_SELECTION');
  const rawIncrement = validVotes / seats * voteEffectPolicy.targetEvents / requested;
  const automaticIncrement = ceilVoteEffectIncrement(rawIncrement), maximum = Math.min(...maxima);
  let increment = 0;
  if (maximum >= 1) { increment = 1; while (increment * 10 <= Math.min(automaticIncrement, maximum)) increment *= 10; }
  return { kind: 'central-estimate' as const, rawIncrement, automaticIncrement, maximum, increment, validVotes };
}
