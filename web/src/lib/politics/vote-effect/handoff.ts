import { parsePoliticsScenario } from '../scenario/validation';
import type { PoliticsScenario } from '../scenario/schema';

export interface VoteEffectHandoff { scenario: PoliticsScenario; label: string }
let pending: VoteEffectHandoff | undefined;
/** A detached one-shot copy; no result ID, fitted arrays or draft ownership. */
export function queueVoteEffectScenario(value: unknown, label: string) {
  pending = { scenario: parsePoliticsScenario(value), label };
}
export function takeVoteEffectScenario() { const input = pending; pending = undefined; return input; }
