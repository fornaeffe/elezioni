import type { CentralBallotCounts } from '../generation/types';
import { centralMunicipalVotes } from '../generation/m01';
import { aggregateM01Votes } from '../generation/m01-counts';
import type { prepareM02Votes } from '../generation/m02';
import { ordinaryBallotTotal, reformListVoteRows } from '../reform-2026/ballot-counts';
import { REFORM } from '../scenario/schema';
import type { PoliticsComputeInputs } from './compute-inputs';

/** Project the surface already prepared for ordinary execution. Do not rebuild
 * physical electorates (whose fixed reconstruction has its own seeded ties). */
export function m02CentralBallots(central: Pick<ReturnType<typeof prepareM02Votes>, 'cells' | 'centralReference' | 'scenario'>): CentralBallotCounts[] {
  const totals = new Map<string, CentralBallotCounts>();
  for (const chamber of central.scenario.renewal === 'joint' ? ['camera', 'senato'] as const : [central.scenario.renewal]) {
    central.cells[chamber].forEach((cell, i) => {
      const key = JSON.stringify([chamber, cell.collegeId]);
      const row = totals.get(key) ?? { chamber, collegeId: cell.collegeId, electors: 0, validVotes: 0 };
      row.electors += cell.electors;
      row.validVotes += cell.electors * central.centralReference[chamber][i].slice(1).reduce((a, b) => a + b, 0);
      totals.set(key, row);
    });
  }
  return [...totals.values()];
}

/** Prepared numerical state is required for M02; no simulation, candidate or
 * preference generation, scrutiny, or forecast draws. This is a central plug-in
 * estimate at the reference date, not the expectation after nonlinear movement,
 * chamber transport and filing. Never feed these fractional counts to scrutiny. */
export function politicsCentralBallots(inputs: PoliticsComputeInputs): CentralBallotCounts[] {
  const g = inputs.generator;
  let rows: CentralBallotCounts[];
  if (g.id === 'M01') {
    const counts = aggregateM01Votes(g.settings, g.data, centralMunicipalVotes(g.settings, g.units), null);
    rows = g.data.geography.colleges.filter(c => c.kind !== 'taa-proportional' && counts.has(c.id)).map(c => {
      const row = counts.get(c.id)!;
      return { chamber: c.chamber, collegeId: c.id, electors: row.electors, validVotes: [...row.votes.values()].reduce((a, b) => a + b, 0) };
    });
  } else {
    rows = g.centralBallots.map(row => ({ ...row }));
  }
  const legal = inputs.legal;
  if (legal.id === REFORM) rows = rows.map(row => {
    const supplied = legal.settings.suppliedVotes.find(s => s.chamber === row.chamber && s.collegeId === row.collegeId)?.votes;
    if (!supplied) return row;
    // C92/C93-sexies; S20/S21: candidate totals already contain linked list
    // votes. Only candidate-free Other ballots form a disjoint contribution.
    const other = new Set(legal.settings.lists[row.chamber].filter(l => l.kind === 'other').map(l => l.id));
    const validVotes = 'candidateTotals' in supplied
      ? [...supplied.candidateTotals.map(c => c.votes), ...reformListVoteRows(supplied).filter(l => other.has(l.listId)).map(l => l.votes)].reduce((a, b) => a + b, 0)
      : ordinaryBallotTotal(supplied);
    return { ...row, validVotes };
  });
  if (rows.some(r => !Number.isSafeInteger(r.electors) || r.electors < 0 || !Number.isFinite(r.validVotes) || r.validVotes < 0 || r.validVotes > r.electors + 1e-7))
    throw new Error('POLITICS_INVALID_CENTRAL_BALLOTS');
  return rows;
}
