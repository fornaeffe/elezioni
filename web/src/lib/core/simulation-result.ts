import type { ScrutinyWarning } from './diagnostics';
import type { ResultTable } from './result-table';
import type { ResultStorage } from './result-storage-types';

export interface SimulationBenchmark {
  execution?: {
    requestedWorkers: number;
    computeWorkers: number;
    maximumWorkers: number;
    estimatedWorkerMemoryMiB: number;
    estimateVersion: string;
    generationMs: number;
    scrutinyMs: number;
    presentationMs: number;
    storageMs: number;
  };
  startedAt: string;
  elapsedMs: number;
  simulations: number;
  dataVersion: string;
  scrutinyAlgorithmId?: string;
  seed?: string;
}

export interface SimulationResult {
  /** Optional archive coverage, including interruption before the first run. */
  completedSimulations?: number;
  storage?: ResultStorage;
  type: 'result';
  status: 'completed' | 'not_implemented';
  tables: ResultTable[];
  warnings: ScrutinyWarning[];
  benchmark: SimulationBenchmark;
}
