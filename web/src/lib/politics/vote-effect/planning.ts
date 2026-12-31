import { requirePoliticsSimulationCount } from '../execution/simulation-limits';
import { requireCount, voteEffectError } from './contract';
import { voteEffectPolicy, type VoteEffectBallotCounts, type VoteEffectDestination,
  type VoteEffectIncrementPlan, type VoteEffectLimit, type VoteEffectPlanningObservation, type VoteEffectRequest } from './types';

const MAX_POWER = 1_000_000_000_000_000; // Largest power of ten represented as a safe integer.
const ballotKey = (chamber: string, college: string) => JSON.stringify([chamber, college]);
export interface VoteEffectPlannerState {
  readonly version: 1; readonly requestKey: string; readonly requested: number;
  readonly completed: number; readonly available: number; readonly validVotes: string;
  readonly limits: readonly VoteEffectLimit[];
}

export function requireVoteEffectIncrement(value: number): number {
  requireCount(value, 'Vote increment', 1);
  let power = 1;
  while (power < value && power < MAX_POWER) power *= 10;
  if (power !== value) voteEffectError('INVALID_INCREMENT', 'Vote increment must be an integer power of ten');
  return value;
}

/** No logarithms: exact powers and values immediately above them stay distinct. */
export function ceilVoteEffectIncrement(value: number): number {
  if (!Number.isFinite(value) || value < 0 || value > MAX_POWER)
    voteEffectError('INVALID_INCREMENT', 'Increment scale must be finite, nonnegative and representable');
  let power = 1;
  while (power < value) power *= 10;
  return power;
}

function floorIncrement(value: number): number {
  if (value < 1) return 0;
  let power = 1;
  while (power < MAX_POWER && power * 10 <= value) power *= 10;
  return power;
}

function safeNumber(value: bigint, label: string): number {
  if (value > BigInt(Number.MAX_SAFE_INTEGER)) voteEffectError('INVALID_COUNT', `${label} exceeds safe integer precision`);
  return Number(value);
}

function countsByDestination(destinations: readonly VoteEffectDestination[], ballots: readonly VoteEffectBallotCounts[]) {
  const expected = new Set(destinations.flatMap(d => d.physical.map(p => ballotKey(d.location.chamber, p.collegeId))));
  const rows = new Map<string, VoteEffectBallotCounts>();
  for (const ballot of ballots) {
    const key = ballotKey(ballot.chamber, ballot.collegeId);
    if (!expected.has(key) || rows.has(key)) voteEffectError('INVALID_OBSERVATION', 'Duplicate, derived or unexpected physical ballot');
    requireCount(ballot.electors, 'Physical electors'); requireCount(ballot.validVotes, 'Physical valid votes');
    if (ballot.validVotes > ballot.electors) voteEffectError('INVALID_OBSERVATION', 'Valid votes exceed physical electors');
    rows.set(key, ballot);
  }
  if (rows.size !== expected.size) voteEffectError('INVALID_OBSERVATION', 'Planning observation lacks a selected physical ballot');
  return destinations.map(d => d.physical.map(p => rows.get(ballotKey(d.location.chamber, p.collegeId))!));
}

/** Streaming planning only: no scrutiny calls, election effects or pilot draws.
 * One byte per requested ID prevents duplicates and retains failed membership. */
export class VoteEffectPlanner {
  private readonly membership: Uint8Array;
  private available = 0;
  private observed = 0;
  private prefix = 0;
  private validVotes = 0n;
  private readonly minima = new Map<VoteEffectLimit['kind'], VoteEffectLimit>();

  constructor(private readonly request: VoteEffectRequest, state?: VoteEffectPlannerState, unavailable: readonly number[] = []) {
    this.membership = new Uint8Array(requirePoliticsSimulationCount(request.snapshot.scenario.execution.simulations));
    if (request.increment.kind === 'manual') requireVoteEffectIncrement(request.increment.votes);
    if (!request.selection.destinations.length) voteEffectError('INVALID_SELECTION', 'Planning requires selected destinations');
    if (state) {
      if (state.version !== 1 || state.requestKey !== request.key || state.requested !== this.membership.length ||
        requireCount(state.completed, 'Planning prefix') > state.requested || requireCount(state.available, 'Available inputs') > state.completed ||
        !/^\d{1,40}$/.test(state.validVotes) || unavailable.length !== state.completed - state.available || new Set(unavailable).size !== unavailable.length)
        voteEffectError('INVALID_CHECKPOINT', 'Invalid planning checkpoint identity or coverage');
      this.membership.fill(1, 0, state.completed);
      for (const id of unavailable) {
        if (requireCount(id, 'Unavailable simulation', 1) > state.completed) voteEffectError('INVALID_CHECKPOINT', 'Unavailable ID outside committed prefix');
        this.membership[id - 1] = 2;
      }
      if (state.limits.length !== (state.available ? 2 : 0) || new Set(state.limits.map(l => l.kind)).size !== state.limits.length ||
        (!state.available && BigInt(state.validVotes) !== 0n)) voteEffectError('INVALID_CHECKPOINT', 'Invalid planning totals/limits');
      for (const limit of state.limits) {
        if (!['electorate-capacity', 'valid-vote-share'].includes(limit.kind) || requireCount(limit.simulation, 'Limit ID', 1) > state.completed ||
          this.membership[limit.simulation - 1] !== 1 || !request.selection.destinations.some(d => d.location.chamber === limit.chamber))
          voteEffectError('INVALID_CHECKPOINT', 'Invalid limiting observation');
        requireCount(limit.maximum, 'Limit maximum'); this.minima.set(limit.kind, { ...limit });
      }
      this.observed = this.prefix = state.completed; this.available = state.available; this.validVotes = BigInt(state.validVotes);
    }
  }

  checkpoint(): VoteEffectPlannerState {
    if (this.observed !== this.prefix) voteEffectError('INVALID_CHECKPOINT', 'Only a contiguous planning prefix can be persisted');
    return { version: 1, requestKey: this.request.key, requested: this.membership.length, completed: this.prefix,
      available: this.available, validVotes: String(this.validVotes), limits: [...this.minima.values()].map(l => ({ ...l })) };
  }

  private account(simulation: number, status: number) {
    this.membership[simulation - 1] = status; this.observed++;
    while (this.membership[this.prefix]) this.prefix++;
  }

  observe(observation: VoteEffectPlanningObservation): void {
    const simulation = requireCount(observation.simulation, 'Planning simulation ID', 1);
    if (simulation > this.membership.length || this.membership[simulation - 1])
      voteEffectError('INVALID_OBSERVATION', 'Planning simulation ID is duplicate or outside the requested range');
    if (observation.kind === 'unavailable') {
      this.account(simulation, 2); return;
    }
    const destinations = this.request.selection.destinations;
    const rows = countsByDestination(destinations, observation.ballots);
    let votes = 0n;
    const limits: VoteEffectLimit[] = [];
    const share = voteEffectPolicy.maximumValidVoteShare;
    for (const [index, destination] of destinations.entries()) {
      const valid = rows[index].reduce((n, r) => n + BigInt(r.validVotes), 0n);
      const reserve = rows[index].reduce((n, r) => n + BigInt(r.electors - r.validVotes), 0n);
      // BigInt keeps floor(alpha * V) exact, including decimal-share boundaries.
      limits.push({ kind: 'valid-vote-share', simulation, chamber: destination.location.chamber,
        maximum: safeNumber(valid * BigInt(share.numerator) / BigInt(share.denominator), 'Valid vote limit') },
      { kind: 'electorate-capacity', simulation, chamber: destination.location.chamber,
        maximum: safeNumber(reserve, 'Available electorate') });
      votes += valid;
    }
    // Commit only after every row and arithmetic check succeeds.
    for (const limit of limits) {
      const prior = this.minima.get(limit.kind);
      if (!prior || limit.maximum < prior.maximum || limit.maximum === prior.maximum &&
        (limit.simulation < prior.simulation || limit.simulation === prior.simulation && limit.chamber < prior.chamber))
        this.minima.set(limit.kind, limit);
    }
    this.validVotes += votes; this.available++; this.account(simulation, 1);
  }

  finish(): VoteEffectIncrementPlan {
    const requested = this.membership.length;
    if (this.observed !== requested) voteEffectError('PLANNING_INCOMPLETE', 'Planning must account for every requested simulation ID');
    const coverage = { requested, available: this.available, unavailable: requested - this.available };
    if (!this.available) return { status: 'blocked', reason: 'no-generable-inputs', coverage };
    const seats = this.request.selection.destinations.reduce((n, d) => n + BigInt(requireCount(d.seatReference.seats, 'Legal scaling seats', 1)), 0n);
    const numerator = this.validVotes * BigInt(voteEffectPolicy.targetEvents);
    const denominator = BigInt(this.available) * seats * BigInt(requested);
    let automaticIncrement = 1;
    while (BigInt(automaticIncrement) * denominator < numerator) {
      if (automaticIncrement === MAX_POWER) voteEffectError('INVALID_INCREMENT', 'Automatic increment exceeds safe power-of-ten precision');
      automaticIncrement *= 10;
    }
    const limits = [...this.minima.values()].sort((a, b) => a.kind < b.kind ? -1 : a.kind > b.kind ? 1 : 0);
    const maximum = Math.min(...limits.map(l => l.maximum));
    const common = { coverage, rawIncrement: Number(numerator) / Number(denominator), automaticIncrement, maximum, limits };
    const increment = this.request.increment;
    if (maximum < 1) return { ...common, status: 'blocked', reason: 'no-capacity' };
    if (increment.kind === 'manual') return increment.votes > maximum
      ? { ...common, status: 'blocked', reason: 'manual-increment-exceeds-limit' }
      : { ...common, status: 'ready', increment: increment.votes, reduced: false };
    const effective = floorIncrement(Math.min(automaticIncrement, maximum));
    return { ...common, status: 'ready', increment: effective, reduced: effective < automaticIncrement };
  }
}

/** Bounded Hamilton allocation. Saturate binding capacities before computing
 * final floors/remainders, then break ties by code-unit order of physical IDs.
 * The same baseline/amount yields the same allocation for every list. */
export function distributeVoteEffectIncrement(destination: VoteEffectDestination,
  ballots: readonly VoteEffectBallotCounts[], increment: number): readonly { collegeId: string; votes: number }[] {
  requireVoteEffectIncrement(increment);
  const [counts] = countsByDestination([destination], ballots);
  const rows = counts.map(c => ({ id: c.collegeId, weight: BigInt(c.electors), capacity: BigInt(c.electors - c.validVotes), votes: 0n }));
  let remaining = BigInt(increment);
  if (rows.reduce((n, r) => n + r.capacity, 0n) < remaining)
    voteEffectError('INSUFFICIENT_CAPACITY', 'Physical ballots cannot receive the common increment');
  while (remaining > 0n) {
    const active = rows.filter(r => r.capacity > 0n);
    const weight = active.reduce((n, r) => n + r.weight, 0n);
    const saturated = active.filter(r => remaining * r.weight >= r.capacity * weight);
    if (saturated.length) {
      for (const row of saturated) { row.votes += row.capacity; remaining -= row.capacity; row.capacity = 0n; }
      continue;
    }
    const round = remaining;
    for (const row of active) {
      const count = round * row.weight / weight;
      row.votes += count; row.capacity -= count; remaining -= count;
    }
    const ranked = active.map(r => ({ row: r, remainder: round * r.weight % weight })).sort((a, b) =>
      a.remainder !== b.remainder ? a.remainder > b.remainder ? -1 : 1 : a.row.id < b.row.id ? -1 : a.row.id > b.row.id ? 1 : 0);
    for (const { row } of ranked) {
      if (!remaining) break;
      row.votes++; row.capacity--; remaining--;
    }
  }
  return rows.sort((a, b) => a.id < b.id ? -1 : a.id > b.id ? 1 : 0).map(r => ({ collegeId: r.id, votes: Number(r.votes) }));
}
