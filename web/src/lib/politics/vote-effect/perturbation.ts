import { REFORM } from '../scenario/schema';
import type { PoliticsSimulationRequest } from '../simulation-scrutiny';
import { requireCount, voteEffectError } from './contract';
import { distributeVoteEffectIncrement, requireVoteEffectIncrement } from './planning';
import { voteEffectAdapters } from './registry';
import type { VoteEffectAddition, VoteEffectElectorates, VoteEffectRequest } from './types';

export function requireVoteEffectBase(analysis: VoteEffectRequest, base: PoliticsSimulationRequest): void {
  const scenario = analysis.snapshot.scenario;
  if (base.algorithmId !== analysis.snapshot.scenario.selection.scrutiny.id || !Number.isSafeInteger(base.simulationId) ||
    base.simulationId < 1 || base.simulationId > analysis.snapshot.scenario.execution.simulations ||
    base.algorithmId === REFORM && (base.input.simulationId !== base.simulationId || base.input.algorithmId !== base.algorithmId))
    voteEffectError('INVALID_INPUT', 'Legal input must identify this analysis law and requested simulation');
  const expected = scenario.renewal === 'joint' ? ['camera', 'senato'] : [scenario.renewal];
  const actual = base.algorithmId === REFORM ? base.input.renewal.kind === 'joint' ? ['camera', 'senato'] : [base.input.renewal.chamber.chamber]
    : base.chambers.map(c => c.context.ramo);
  if (actual.length !== expected.length || new Set(actual).size !== actual.length || expected.some(c => !actual.includes(c)))
    voteEffectError('INVALID_INPUT', 'Legal input must contain exactly the renewed chambers');
  if (base.algorithmId === REFORM && base.input.geographyVersion !== scenario.data.lawAssets[REFORM].geography.version)
    voteEffectError('GEOGRAPHY_MISMATCH', 'Legal input must use the pinned analysis geography');
}

export function voteEffectBallotCounts(analysis: VoteEffectRequest, base: PoliticsSimulationRequest, electorates?: VoteEffectElectorates) {
  requireVoteEffectBase(analysis, base);
  return base.algorithmId === REFORM ? voteEffectAdapters[REFORM].readBallots(base, analysis.selection)
    : voteEffectAdapters[base.algorithmId].readBallots(base, analysis.selection, electorates);
}

/** No generation or scrutiny occurs here. Zero is an internal identity probe;
 * public/manual amounts continue to require strictly positive powers of ten. */
export function perturbVoteEffectInput(analysis: VoteEffectRequest, base: PoliticsSimulationRequest,
  listId: string, increment: number, electorates?: VoteEffectElectorates): PoliticsSimulationRequest {
  requireVoteEffectBase(analysis, base);
  requireCount(increment, 'Counterfactual vote increment');
  if (!analysis.selection.alternatives.some(a => a.listId === listId && !a.issues.length))
    voteEffectError('UNAVAILABLE_LIST', 'List is not an available voting alternative across the selected destinations');
  if (!increment) return structuredClone(base);
  requireVoteEffectIncrement(increment);
  const counts = voteEffectBallotCounts(analysis, base, electorates);
  const additions: VoteEffectAddition[] = analysis.selection.destinations.flatMap(d => {
    const local = counts.filter(c => c.chamber === d.location.chamber);
    return distributeVoteEffectIncrement(d, local, increment).map(a => ({ ...a, chamber: d.location.chamber,
      inputCode: d.physical.find(p => p.collegeId === a.collegeId)!.inputCode }));
  });
  return base.algorithmId === REFORM ? voteEffectAdapters[REFORM].perturb(base, listId, additions)
    : voteEffectAdapters[base.algorithmId].perturb(base, listId, additions);
}

export function voteEffectEndowments(base: PoliticsSimulationRequest) {
  return base.algorithmId === REFORM ? voteEffectAdapters[REFORM].endowments(base) : voteEffectAdapters[base.algorithmId].endowments(base);
}
