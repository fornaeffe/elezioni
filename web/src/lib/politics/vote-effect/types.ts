import type { Chamber, LawId, Location, PoliticsScenario } from '../scenario/schema';
import type { PoliticalSeatUnit } from '../seat-units';

export const VOTE_EFFECT_VERSION = 1;
export const DEFAULT_VOTE_EFFECT_SIMULATIONS = 1000;
export const voteEffectPolicy = Object.freeze({
  id: 'vote-effect-direct-power10-v1',
  targetEvents: 10,
  maximumValidVoteShare: Object.freeze({ numerator: 1, denominator: 100 }),
  distribution: 'electorate-capacity-largest-remainder-v1',
  preferences: 'no-new-preferences',
  randomness: 'ordinary-sequential-streams',
} as const);

export type VoteEffectMode = 'joint' | Chamber;
export type VoteEffectIncrement = { readonly kind: 'automatic' } | { readonly kind: 'manual'; readonly votes: number };

export interface VoteEffectSnapshot {
  readonly kind: 'vote-effect-snapshot';
  readonly version: typeof VOTE_EFFECT_VERSION;
  readonly scenario: PoliticsScenario;
  readonly scenarioSha256: string;
}

export interface VoteEffectPhysicalBallot {
  /** Generator's physical college ID, never a derived TAA view. */
  readonly collegeId: string;
  /** Legal-input address: Rosatellum UNI_COD, reform college ID. */
  readonly inputCode: string;
  readonly filingLocation: Location;
}

export interface VoteEffectDestination {
  readonly location: Location;
  readonly name: string;
  readonly physical: readonly VoteEffectPhysicalBallot[];
  /** Municipal footprint establishes relevance, not exact submunicipal overlap. */
  readonly municipalities: readonly string[];
  /** Scaling heuristic, not the number of elected people in any simulation. */
  readonly seatReference: {
    readonly scope: 'college' | 'territory' | 'constituency' | 'chamber';
    readonly code: string;
    readonly seats: number;
  };
}

export interface VoteEffectCatalogue {
  readonly law: LawId;
  readonly geographyVersion: string;
  readonly seatsVersion: string;
  readonly destinations: readonly VoteEffectDestination[];
}

export interface VoteEffectAlternative {
  readonly listId: string;
  readonly issues: readonly {
    readonly reason: 'aggregate-other' | 'not-filed' | 'partial-filing';
    readonly chamber: Chamber | null;
  }[];
}

export interface VoteEffectSelection {
  readonly mode: VoteEffectMode;
  readonly destinations: readonly VoteEffectDestination[];
  readonly alternatives: readonly VoteEffectAlternative[];
}

/** Initial request identity. Compute provenance/checkpoints are bound in VE-03. */
export interface VoteEffectRequest {
  readonly kind: 'vote-effect-request';
  readonly version: typeof VOTE_EFFECT_VERSION;
  readonly id: string;
  readonly owner: string;
  readonly key: string;
  readonly snapshot: VoteEffectSnapshot;
  readonly selection: VoteEffectSelection;
  readonly increment: VoteEffectIncrement;
  readonly policy: typeof voteEffectPolicy;
}

/** Producer must count validated physical ballots, including candidate/subject-only
 * votes and supplied overrides. Derived totals must not be added a second time. */
export interface VoteEffectBallotCounts {
  readonly chamber: Chamber;
  readonly collegeId: string;
  readonly electors: number;
  readonly validVotes: number;
}

export type VoteEffectPlanningObservation =
  | { readonly simulation: number; readonly kind: 'available'; readonly ballots: readonly VoteEffectBallotCounts[] }
  | { readonly simulation: number; readonly kind: 'unavailable' };

export interface VoteEffectLimit {
  readonly kind: 'valid-vote-share' | 'electorate-capacity';
  readonly simulation: number;
  readonly chamber: Chamber;
  readonly maximum: number;
}

export type VoteEffectIncrementPlan = {
  readonly coverage: { readonly requested: number; readonly available: number; readonly unavailable: number };
} & (
  | { readonly status: 'blocked'; readonly reason: 'no-generable-inputs' }
  | {
    readonly rawIncrement: number;
    readonly automaticIncrement: number;
    readonly maximum: number;
    readonly limits: readonly VoteEffectLimit[];
  } & (
    | { readonly status: 'ready'; readonly increment: number; readonly reduced: boolean }
    | { readonly status: 'blocked'; readonly reason: 'no-capacity' | 'manual-increment-exceeds-limit' }
  )
);

/** Rosatellum scrutiny inputs omit electorates. Supply the exact generator's
 * physical electorates separately; never infer them from valid vote counts. */
export type VoteEffectElectorates = ReadonlyMap<string, { readonly electors: number }>;

export interface VoteEffectAddition {
  readonly chamber: Chamber;
  readonly collegeId: string;
  readonly inputCode: string;
  readonly votes: number;
}

export interface VoteEffectBounds { readonly lower: number; readonly upper: number }

export type VoteEffectScope = {
  readonly id: string;
  readonly kind: 'local';
  readonly chambers: readonly [Chamber];
  readonly destination: VoteEffectDestination;
} | {
  readonly id: string;
  readonly kind: 'national';
  readonly chambers: readonly Chamber[];
  readonly destination: null;
};

export interface VoteEffectResultLayout {
  readonly requestKey: string;
  readonly key: string;
  readonly law: LawId;
  readonly requested: number;
  readonly units: readonly PoliticalSeatUnit[];
  readonly scopes: readonly VoteEffectScope[];
  readonly chamberSeats: Readonly<Partial<Record<Chamber, number>>>;
  /** Dense, stable cell order shared by projections and compact worker batches. */
  readonly cells: readonly { readonly unit: number; readonly scope: number; readonly capacity: number }[];
}

export interface VoteEffectSeatSample {
  readonly layoutKey: string;
  readonly simulation: number;
  readonly bounds: readonly VoteEffectBounds[];
}

export interface VoteEffectDeltaBatch {
  readonly layoutKey: string;
  readonly simulation: number;
  readonly alternatives: readonly { readonly listId: string; readonly differences: readonly VoteEffectBounds[] }[];
}

export interface VoteEffectProbability extends VoteEffectBounds {
  readonly events: number;
  readonly unknown: number;
}

/** The three measures only. Coverage and counts explain their precision; no
 * event-count threshold suppresses small but useful observations. */
export interface VoteEffectMeasures {
  readonly positive: VoteEffectProbability;
  readonly negative: VoteEffectProbability;
  readonly mean: VoteEffectBounds;
  readonly exactPairs: number;
}

export interface VoteEffectStatistics {
  readonly layoutKey: string;
  readonly requested: number;
  readonly processed: number;
  readonly increment: number;
  readonly alternatives: readonly { readonly listId: string; readonly measures: readonly VoteEffectMeasures[] }[];
}
