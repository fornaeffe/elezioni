import type { Chamber, LawId } from '../scenario/schema';
import type { PoliticsSimulationRequest, PoliticsSimulationResult } from '../simulation-scrutiny';
import type { VoteEffectAddition, VoteEffectBallotCounts, VoteEffectElectorates, VoteEffectSelection } from './types';

export interface VoteEffectOwnedSeat {
  readonly unitId: string;
  readonly address: { readonly kind: 'college' | 'uninominal' | 'territory'; readonly code: string | null };
}
export interface VoteEffectSeatLedger {
  readonly filled: readonly VoteEffectOwnedSeat[];
  readonly possible: readonly VoteEffectOwnedSeat[];
  readonly unknownSeats: number;
}

export interface VoteEffectLawAdapter<L extends LawId> {
  readBallots(input: Extract<PoliticsSimulationRequest, { algorithmId: L }>, selection: VoteEffectSelection,
    electorates?: VoteEffectElectorates): readonly VoteEffectBallotCounts[];
  perturb(input: Extract<PoliticsSimulationRequest, { algorithmId: L }>, listId: string,
    additions: readonly VoteEffectAddition[]): Extract<PoliticsSimulationRequest, { algorithmId: L }>;
  endowments(input: Extract<PoliticsSimulationRequest, { algorithmId: L }>): Readonly<Partial<Record<Chamber, number>>>;
  ledger(input: Extract<PoliticsSimulationRequest, { algorithmId: L }>, result: Extract<PoliticsSimulationResult, { algorithmId: L }> | undefined,
    chamber: Chamber, capacity: number): VoteEffectSeatLedger;
}
