import { REFORM, ROSATELLUM, type LawId, type PoliticsScenario } from '../scenario/schema';
import { activeGenerator, requirePair } from '../scenario/registry';
import { reformVoteEffectAdapter } from './reform';
import { rosatellumVoteEffectAdapter } from './rosatellum';

export const voteEffectAdapters = {
  [REFORM]: reformVoteEffectAdapter,
  [ROSATELLUM]: rosatellumVoteEffectAdapter,
};

/** Analysis metadata only: this does not register alternative scrutiny rules. */
export const voteEffectLaws = {
  [REFORM]: { id: 'vote-effect-reform-v1', law: REFORM, destinationLevels: ['college'],
    electedOwners: 'final-personal-affiliation' },
  [ROSATELLUM]: { id: 'vote-effect-rosatellum-v1', law: ROSATELLUM,
    destinationLevels: ['plurinominal', 'uninominal'], electedOwners: 'disjoint-list-and-uninominal-ticket' },
} as const satisfies Record<LawId, unknown>;

export function requireVoteEffectLaw(scenario: PoliticsScenario) {
  const law = scenario.selection.scrutiny.id;
  requirePair(law, activeGenerator(scenario).id);
  return voteEffectLaws[law];
}
