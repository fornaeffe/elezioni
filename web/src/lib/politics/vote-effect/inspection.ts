import { loadExecutionData, type ExecutionReaders } from '../execution/assets';
import { parsePoliticsScenario } from '../scenario/validation';
import { REFORM } from '../scenario/schema';
import type { SeatTableBundle } from '../reform-2026/endowments';
import type { RosatellumSeats } from '../execution/rosatellum';
import { buildVoteEffectCatalogue } from './geography';
import { createVoteEffectSnapshot } from './snapshot';

/** Read pinned metadata and validate the active scenario. No original-column
 * chunks, fitting, vote generation or scrutiny are needed to choose colleges. */
export async function inspectVoteEffectScenario(value: unknown, readers: ExecutionReaders) {
  const scenario = parsePoliticsScenario(value), data = await loadExecutionData(scenario, readers);
  const snapshot = await createVoteEffectSnapshot(scenario, data.domain, scenario.execution.simulations);
  const catalogue = buildVoteEffectCatalogue(scenario, data.geography, scenario.selection.scrutiny.id === REFORM
    ? { law: REFORM, seats: data.seats as SeatTableBundle }
    : { law: scenario.selection.scrutiny.id, seats: data.seats as RosatellumSeats });
  return { snapshot, catalogue };
}
export type VoteEffectInspection = Awaited<ReturnType<typeof inspectVoteEffectScenario>>;
