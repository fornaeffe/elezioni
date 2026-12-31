import type { PoliticsExecutionContext, PreparationSummary } from '../execution/client';
import type { PoliticsScenario } from '../scenario/schema';
import { parsePoliticsScenario } from '../scenario/validation';
import { requirePoliticsSimulationCount } from '../execution/simulation-limits';
import { DEFAULT_VOTE_EFFECT_SIMULATIONS } from './types';
import type { VoteEffectCheckpoint } from './session';

export interface VoteEffectPreparation extends PoliticsExecutionContext {
  preparation: PreparationSummary; note?: string;
}
export type VoteEffectPreparer = (scenario: PoliticsScenario, source?: VoteEffectCheckpoint, strict?: boolean) => Promise<VoteEffectPreparation>;
export function voteEffectScenario(value: unknown, simulations = DEFAULT_VOTE_EFFECT_SIMULATIONS): PoliticsScenario {
  const scenario = parsePoliticsScenario(value);
  requirePoliticsSimulationCount(simulations);
  return { ...scenario, execution: { ...scenario.execution, simulations } };
}
/** Restore against its ORIGINAL full scenario, then let the ordinary verified
 * stage cache decide reuse for the target. Never rebind a portable checkpoint. */
export async function prepareVoteEffectSource(runtime: {
  prepare(scenario: PoliticsScenario, force?: boolean, checkpoint?: NonNullable<VoteEffectCheckpoint['checkpoint']>): Promise<PreparationSummary>;
  executionContext(): Promise<PoliticsExecutionContext>;
}, scenario: PoliticsScenario, source?: VoteEffectCheckpoint, strict = false): Promise<VoteEffectPreparation> {
  let note: string | undefined;
  if (source?.checkpoint) {
    try { await runtime.prepare(source.scenario, false, source.checkpoint); }
    catch (error) {
      if (strict) throw error;
      note = 'Checkpoint facoltativo non riutilizzabile; preparazione ordinaria.';
    }
  }
  const preparation = await runtime.prepare(scenario);
  return { ...await runtime.executionContext(), preparation, note };
}
