/** Per invocation, coordinator wall durations. Worker evidence contains summed
 * compute durations: those may overlap and must never be subtracted from wall time. */
export interface VoteEffectMeasurements {
  workers: { planning: number; analysis: number };
  wallMs: { planning: number; analysis: number; initialization: number; aggregation: number; sealing: number; storage: number };
  commits: number;
}
export const voteEffectMeasurements = (): VoteEffectMeasurements => ({ workers: { planning: 0, analysis: 0 },
  wallMs: { planning: 0, analysis: 0, initialization: 0, aggregation: 0, sealing: 0, storage: 0 }, commits: 0 });
