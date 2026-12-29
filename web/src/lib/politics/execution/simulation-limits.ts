/** Shared metadata bound; it is not a measured execution-time guarantee. */
export const MAX_POLITICS_SIMULATIONS = 64 * 1024 * 1024 / 64;

export function requirePoliticsSimulationCount(count: number): number {
  if (!Number.isSafeInteger(count) || count < 1)
    throw new RangeError('Expected a positive safe simulation count');
  if (count > MAX_POLITICS_SIMULATIONS)
    throw new RangeError('Simulation membership exceeds the 64 MiB session metadata budget');
  return count;
}
