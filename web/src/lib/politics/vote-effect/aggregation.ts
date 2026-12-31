import { politicalSeatUnits } from '../seat-units';
import { canonicalJson } from '../scenario/dependencies';
import { chambers, REFORM, type Chamber } from '../scenario/schema';
import { locationKey } from '../scenario/validation';
import type { PoliticsSimulationRequest, PoliticsSimulationResult } from '../simulation-scrutiny';
import { freezeContract, requireCount, voteEffectError } from './contract';
import { requirePoliticsSimulationCount } from '../execution/simulation-limits';
import { requireVoteEffectIncrement } from './planning';
import { requireVoteEffectBase, voteEffectEndowments } from './perturbation';
import { voteEffectAdapters } from './registry';
import type { VoteEffectOwnedSeat, VoteEffectSeatLedger } from './adapter';
import type { VoteEffectBounds, VoteEffectDeltaBatch, VoteEffectRequest, VoteEffectResultLayout,
  VoteEffectScope, VoteEffectSeatSample, VoteEffectStatistics } from './types';
export interface VoteEffectAggregateState {
  readonly version: 1; readonly layoutKey: string; readonly increment: number;
  readonly completed: number; readonly columns: readonly Float64Array[];
}

/** Endowments come from the pinned input/seat tables, not observed winners. */
export function createVoteEffectResultLayout(analysis: VoteEffectRequest, endowments: Readonly<Partial<Record<Chamber, number>>>): VoteEffectResultLayout {
  const scenario = analysis.snapshot.scenario;
  const active = scenario.renewal === 'joint' ? chambers : [scenario.renewal];
  if (Object.keys(endowments).length !== active.length || active.some(c => endowments[c] === undefined))
    voteEffectError('INVALID_ENDOWMENT', 'Supply exactly the renewed chamber endowments');
  for (const c of active) requireCount(endowments[c]!, 'Domestic seat endowment', 1);
  const units = politicalSeatUnits(scenario, scenario.selection.scrutiny.id, true);
  const scopes: VoteEffectScope[] = [
    ...analysis.selection.destinations.map(d => ({ id: `local:${locationKey(d.location)}`, kind: 'local' as const,
      chambers: [d.location.chamber] as const, destination: d })),
    ...active.map(c => ({ id: `national:${c}`, kind: 'national' as const, chambers: [c], destination: null })),
    { id: 'national:total', kind: 'national', chambers: active, destination: null },
  ];
  const other = new Set(scenario.subjects.lists.filter(l => l.kind === 'other').map(l => `list:${l.id}`));
  const cells = scopes.flatMap((s, scope) => units.map((u, unit) => ({ scope, unit,
    capacity: other.has(u.id) ? 0 : requireCount(s.chambers.reduce((n, c) => n + endowments[c]!, 0), 'Scope seat endowment', 1) })));
  const identity = { requestKey: analysis.key, units, scopes, chamberSeats: endowments };
  return freezeContract(structuredClone({ ...identity, law: scenario.selection.scrutiny.id,
    requested: scenario.execution.simulations, key: canonicalJson({ contract: 'vote-effect-results-v1', requestKey: analysis.key,
      units: units.map(u => u.id), scopes: scopes.map(s => s.id), chamberSeats: endowments }), cells }));
}

function localSeat(layout: VoteEffectResultLayout, scope: VoteEffectScope, seat: VoteEffectOwnedSeat): boolean {
  if (scope.kind === 'national') return true;
  const destination = scope.destination;
  if (layout.law === REFORM) return seat.address.kind === 'college' && seat.address.code === destination.location.code;
  return seat.address.kind === 'college' ? destination.location.level === 'plurinominal' && seat.address.code === destination.location.code
    : seat.address.kind === 'uninominal' && destination.physical.some(p => p.inputCode === seat.address.code);
}

export function projectVoteEffectSeats(analysis: VoteEffectRequest, layout: VoteEffectResultLayout, simulation: number,
  input?: PoliticsSimulationRequest, result?: PoliticsSimulationResult): VoteEffectSeatSample {
  if (layout.requestKey !== analysis.key || requireCount(simulation, 'Result simulation ID', 1) > layout.requested)
    voteEffectError('INVALID_SAMPLE', 'Result layout or simulation belongs to a different analysis');
  if (input) {
    requireVoteEffectBase(analysis, input);
    if (input.simulationId !== simulation || canonicalJson(voteEffectEndowments(input)) !== canonicalJson(layout.chamberSeats))
      voteEffectError('INVALID_SAMPLE', 'Result input has a different simulation or seat endowment');
  }
  if (result && (!input || result.simulationId !== simulation || result.algorithmId !== input.algorithmId))
    voteEffectError('INVALID_SAMPLE', 'Scrutiny result must match the paired input');
  const ledgers = new Map<Chamber, VoteEffectSeatLedger>();
  for (const chamber of Object.keys(layout.chamberSeats) as Chamber[]) {
    const capacity = layout.chamberSeats[chamber]!;
    const ledger = input?.algorithmId === REFORM
      ? voteEffectAdapters[REFORM].ledger(input, result?.algorithmId === REFORM ? result : undefined, chamber, capacity)
      : input ? voteEffectAdapters[input.algorithmId].ledger(input, result && result.algorithmId !== REFORM ? result : undefined, chamber, capacity)
        : { filled: [], possible: [], unknownSeats: capacity };
    if (ledger.filled.length + ledger.unknownSeats > capacity || ledger.filled.some(s => !layout.units.some(u => u.id === s.unitId)))
      voteEffectError('INVALID_SAMPLE', 'Seat ledger exceeds its endowment or contains an unknown owner');
    ledgers.set(chamber, ledger);
  }
  const grouped = layout.scopes.map(scope => {
    const lower = new Map<string, number>(), upper = new Map<string, number>();
    for (const chamber of scope.chambers) {
      const ledger = ledgers.get(chamber)!;
      const counts = new Map<string, number>();
      for (const seat of ledger.filled) if (localSeat(layout, scope, seat)) counts.set(seat.unitId, (counts.get(seat.unitId) ?? 0) + 1);
      const possible = new Set(ledger.possible.filter(s => localSeat(layout, scope, s)).map(s => s.unitId));
      for (const unit of layout.units) {
        const confirmed = counts.get(unit.id) ?? 0;
        lower.set(unit.id, (lower.get(unit.id) ?? 0) + confirmed);
        upper.set(unit.id, (upper.get(unit.id) ?? 0) + confirmed + (!input || possible.has(unit.id) ? ledger.unknownSeats : 0));
      }
    }
    return { lower, upper };
  });
  return { simulation, layoutKey: layout.key, bounds: layout.cells.map(cell => {
    if (!cell.capacity) return { lower: 0, upper: 0 };
    const group = grouped[cell.scope], id = layout.units[cell.unit].id;
    return { lower: group.lower.get(id)!, upper: group.upper.get(id)! };
  }) };
}

function requireBounds(bound: VoteEffectBounds, capacity: number, signed: boolean) {
  if (!Number.isSafeInteger(bound.lower) || !Number.isSafeInteger(bound.upper) || bound.lower > bound.upper ||
    bound.lower < (signed ? -capacity : 0) || bound.upper > capacity)
    voteEffectError('INVALID_SAMPLE', 'Invalid or out-of-endowment seat bounds');
}

export function voteEffectDifferences(layout: VoteEffectResultLayout, base: VoteEffectSeatSample, counterfactual: VoteEffectSeatSample): readonly VoteEffectBounds[] {
  if (base.layoutKey !== layout.key || counterfactual.layoutKey !== layout.key || base.simulation !== counterfactual.simulation ||
    !Number.isSafeInteger(base.simulation) || base.simulation < 1 || base.simulation > layout.requested ||
    base.bounds.length !== layout.cells.length || counterfactual.bounds.length !== layout.cells.length)
    voteEffectError('INVALID_SAMPLE', 'Compare only the same simulation, layout and complete set of cells');
  return layout.cells.map((cell, index) => {
    requireBounds(base.bounds[index], cell.capacity, false); requireBounds(counterfactual.bounds[index], cell.capacity, false);
    return { lower: counterfactual.bounds[index].lower - base.bounds[index].upper,
      upper: counterfactual.bounds[index].upper - base.bounds[index].lower };
  });
}

/** A commit contains every alternative of ONE simulation. This matches the
 * ordered pool's atomic persistence boundary and needs one membership byte/ID. */
export class VoteEffectAccumulator {
  private readonly membership: Uint8Array;
  private processed = 0;
  private prefix = 0;
  private readonly alternatives: readonly string[];
  private readonly columns: readonly Float64Array[];

  constructor(analysis: VoteEffectRequest, private readonly layout: VoteEffectResultLayout, private readonly increment: number,
    state?: VoteEffectAggregateState) {
    if (layout.requestKey !== analysis.key) voteEffectError('INVALID_SAMPLE', 'Accumulator layout belongs to another analysis');
    requireVoteEffectIncrement(increment);
    this.membership = new Uint8Array(requirePoliticsSimulationCount(layout.requested));
    this.alternatives = analysis.selection.alternatives.filter(a => !a.issues.length).map(a => a.listId);
    if (!this.alternatives.length) voteEffectError('UNAVAILABLE_LIST', 'No voting alternatives to aggregate');
    const cells = layout.cells.length * this.alternatives.length;
    if (!Number.isSafeInteger(cells) || cells * 7 * 8 > 64 * 1024 * 1024 ||
      layout.cells.some(c => !Number.isSafeInteger(c.capacity * layout.requested)))
      voteEffectError('AGGREGATION_CAPACITY', 'Aggregate columns exceed the metadata or exact-sum budget');
    // Positive, negative, positive-unknown, negative-unknown, lower sum, upper sum, exact pairs.
    this.columns = Array.from({ length: 7 }, () => new Float64Array(cells));
    if (state) {
      if (state.version !== 1 || state.layoutKey !== layout.key || state.increment !== increment ||
        requireCount(state.completed, 'Aggregate prefix') > layout.requested || state.columns.length !== 7 ||
        state.columns.some(c => !(c instanceof Float64Array) || c.length !== cells || c.some(v => !Number.isSafeInteger(v))))
        voteEffectError('INVALID_CHECKPOINT', 'Invalid aggregate checkpoint identity or columns');
      for (let at = 0; at < cells; at++) {
        const [p, n, pu, nu, lo, hi, exact] = state.columns.map(c => c[at]), cap = layout.cells[at % layout.cells.length].capacity * state.completed;
        if ([p, n, pu, nu, exact].some(v => v < 0 || v > state.completed) || p + n + pu > state.completed || p + n + nu > state.completed ||
          lo > hi || lo < -cap || hi > cap) voteEffectError('INVALID_CHECKPOINT', 'Aggregate checkpoint violates coverage or bounds');
      }
      this.columns.forEach((c, i) => c.set(state.columns[i]));
      this.processed = this.prefix = state.completed; this.membership.fill(1, 0, state.completed);
    }
  }

  checkpoint(): VoteEffectAggregateState {
    if (this.processed !== this.prefix) voteEffectError('INVALID_CHECKPOINT', 'Only a contiguous aggregate prefix can be persisted');
    return { version: 1, layoutKey: this.layout.key, increment: this.increment, completed: this.prefix, columns: this.columns.map(c => c.slice()) };
  }

  observe(batch: VoteEffectDeltaBatch): void {
    const simulation = requireCount(batch.simulation, 'Aggregate simulation ID', 1);
    if (batch.layoutKey !== this.layout.key || simulation > this.membership.length || this.membership[simulation - 1] ||
      batch.alternatives.length !== this.alternatives.length || new Set(batch.alternatives.map(a => a.listId)).size !== this.alternatives.length)
      voteEffectError('INVALID_SAMPLE', 'Duplicate simulation or incompatible aggregate batch');
    const ordered = this.alternatives.map(id => batch.alternatives.find(a => a.listId === id));
    for (const row of ordered) {
      if (!row || row.differences.length !== this.layout.cells.length) voteEffectError('INVALID_SAMPLE', 'Every alternative must supply every delta cell');
      row.differences.forEach((b, i) => requireBounds(b, this.layout.cells[i].capacity, true));
    }
    for (const [alternative, row] of ordered.entries()) for (const [cell, b] of row!.differences.entries()) {
      const at = alternative * this.layout.cells.length + cell;
      if (b.lower > 0) this.columns[0][at]++; else if (b.upper > 0) this.columns[2][at]++;
      if (b.upper < 0) this.columns[1][at]++; else if (b.lower < 0) this.columns[3][at]++;
      this.columns[4][at] += b.lower; this.columns[5][at] += b.upper;
      if (b.lower === b.upper) this.columns[6][at]++;
    }
    this.membership[simulation - 1] = 1; this.processed++;
    while (this.membership[this.prefix]) this.prefix++;
  }

  statistics(): VoteEffectStatistics {
    const n = this.membership.length, missing = n - this.processed;
    return { layoutKey: this.layout.key, requested: n, processed: this.processed, increment: this.increment,
      alternatives: this.alternatives.map((listId, alternative) => ({ listId, measures: this.layout.cells.map((cell, i) => {
        const at = alternative * this.layout.cells.length + i, [positive, negative, posUnknown, negUnknown, lower, upper, exact] = this.columns.map(c => c[at]);
        const unobserved = cell.capacity ? missing : 0;
        return { positive: { events: positive, unknown: posUnknown + unobserved, lower: positive / n, upper: (positive + posUnknown + unobserved) / n },
          negative: { events: negative, unknown: negUnknown + unobserved, lower: negative / n, upper: (negative + negUnknown + unobserved) / n },
          mean: { lower: (lower - missing * cell.capacity) / n, upper: (upper + missing * cell.capacity) / n }, exactPairs: exact };
      }) })) };
  }
}
