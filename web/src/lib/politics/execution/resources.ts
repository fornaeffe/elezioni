import { planReformWorkers, requireReformWorkerCount, type WorkerResourceHints } from '../../core/reform-worker-capacity';
import { retainedBytes } from '../reform-2026/vote-share/fit-resources';
import type { PoliticsComputePacket } from '../../workers/politics-compute';
import type { PoliticsScenario } from '../scenario/schema';
import { activeGenerator, requirePair } from '../scenario/registry';
import { requirePoliticsSimulationCount } from './simulation-limits';

/** Packet copies plus generation/legal scratch. Rosatellum's full national
 * candidate matrices need the original 1536 MiB scrutiny budget until CP-08
 * measures the common adapter; estimates are labelled, never free-RAM claims. */
export function politicsScratchBytes(s: PoliticsScenario) {
  return (s.selection.scrutiny.id === 'politiche-r-parity-v1' ? 1536 : activeGenerator(s).id === 'M01' ? 640 : 512) * 1024 * 1024;
}
export function politicsCapacity(packet: PoliticsComputePacket, hints: WorkerResourceHints, retainedCoordinatorBytes = 0, additionalWorkerBytes = 0) {
  if (!Number.isSafeInteger(retainedCoordinatorBytes) || retainedCoordinatorBytes < 0) throw new Error('Invalid coordinator memory estimate');
  const s = packet.scenario as PoliticsScenario, bytes = retainedBytes(packet), MiB = 1024 * 1024;
  // Include initialization/GC and the pending legal/result batch, not just the
  // serialized packet. Four is the provisional automatic ceiling following the
  // Chrome 157 investigation; CPU-based explicit choices remain selectable.
  if (!Number.isSafeInteger(additionalWorkerBytes) || additionalWorkerBytes < 0) throw new Error('Invalid additional worker memory estimate');
  const scratch = politicsScratchBytes(s) + additionalWorkerBytes;
  const capacity = planReformWorkers(hints, 768 * MiB + 2 * bytes + retainedCoordinatorBytes, scratch + 2 * bytes,
    { budgetBytes: 3072 * MiB, coordinatorBytes: 768 * MiB + retainedCoordinatorBytes, perWorkerBytes: scratch + bytes });
  return { ...capacity, recommended: Math.min(4, capacity.recommended), maximumAutomaticWorkers: 4,
    estimateVersion: `${capacity.estimateVersion}/common-worker-memory-v2` };
}
export function politicsRunResources(s: PoliticsScenario, capacity: ReturnType<typeof politicsCapacity>) {
  requirePair(s.selection.scrutiny.id, activeGenerator(s).id);
  requirePoliticsSimulationCount(s.execution.simulations);
  const requested = s.execution.workers.kind === 'fixed'
    ? requireReformWorkerCount(s.execution.workers.count, capacity.maximum) : capacity.recommended;
  return { requested, actual: Math.min(requested, s.execution.simulations) };
}
