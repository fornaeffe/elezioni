import { byteHash } from '../reform-2026/vote-share/source-codec';
import { canonicalJson } from '../scenario/dependencies';
import { parsePoliticsScenario, ScenarioValidationError, validateActiveScenario, type DomainContext } from '../scenario/validation';
import { requirePoliticsSimulationCount } from '../execution/simulation-limits';
import { freezeContract, voteEffectError } from './contract';
import { requireVoteEffectLaw } from './registry';
import { DEFAULT_VOTE_EFFECT_SIMULATIONS, VOTE_EFFECT_VERSION, voteEffectPolicy,
  type VoteEffectCatalogue, type VoteEffectIncrement, type VoteEffectMode,
  type VoteEffectRequest, type VoteEffectSnapshot } from './types';
import type { Location } from '../scenario/schema';
import { selectVoteEffectDestinations } from './geography';
import { requireVoteEffectIncrement } from './planning';

const fingerprint = (value: unknown) => byteHash(new TextEncoder().encode(canonicalJson(value)));

export async function createVoteEffectSnapshot(value: unknown, domain: DomainContext,
  simulations = DEFAULT_VOTE_EFFECT_SIMULATIONS): Promise<VoteEffectSnapshot> {
  try { requirePoliticsSimulationCount(simulations); }
  catch (cause) { voteEffectError('INVALID_SIMULATIONS', cause instanceof Error ? cause.message : String(cause)); }
  const source = parsePoliticsScenario(value);
  const scenario = { ...source, execution: { ...source.execution, simulations } };
  const issues = validateActiveScenario(scenario, domain);
  if (issues.length) throw new ScenarioValidationError(issues);
  requireVoteEffectLaw(scenario);
  return freezeContract({ kind: 'vote-effect-snapshot', version: VOTE_EFFECT_VERSION,
    scenario, scenarioSha256: await fingerprint(scenario) });
}

export async function createVoteEffectRequest(snapshot: VoteEffectSnapshot, catalogue: VoteEffectCatalogue,
  options: { id: string; owner: string; destinations: readonly Location[]; mode?: VoteEffectMode; increment?: VoteEffectIncrement }): Promise<VoteEffectRequest> {
  const { id, owner } = options;
  if (!id.trim() || !owner.trim()) voteEffectError('INVALID_IDENTITY', 'Analysis ID and owner must be nonempty');
  const selection = selectVoteEffectDestinations(snapshot.scenario, catalogue, options.destinations, options.mode);
  if (!selection.alternatives.some(a => a.issues.length === 0))
    voteEffectError('NO_VOTABLE_LISTS', 'No individual list is filed across all selected physical ballots');
  const increment = freezeContract(structuredClone(options.increment ?? { kind: 'automatic' as const }));
  if (increment.kind === 'manual') requireVoteEffectIncrement(increment.votes);
  const content = { version: VOTE_EFFECT_VERSION, scenarioSha256: snapshot.scenarioSha256,
    selection: { mode: selection.mode, destinations: selection.destinations.map(d => d.location) },
    increment, policy: voteEffectPolicy };
  return freezeContract({ kind: 'vote-effect-request', version: VOTE_EFFECT_VERSION, id, owner,
    key: await fingerprint(content), snapshot, selection, increment, policy: voteEffectPolicy });
}
