import type { ExportScenario } from './export-scenario';
import type { SimulationResult } from './simulation-result';

export interface StoredResult {
  /** Immutable payload lives once in the checkpoints store, keyed by this ID. */
  fittedState?: 'politics-checkpoint' | 'reform-session';
  politics?: { run: import('../politics/scenario/envelopes').PoliticsResultEnvelope;
    checkpoint: import('../politics/scenario/envelopes').PoliticsCheckpoint | null };
  fitFile?: import('../politics/reform-2026/vote-share/checkpoint').PortableFitFile;
  id: string;
  owner: string;
  scenario: ExportScenario;
  result: SimulationResult;
  exports: string[];
  metadataCounts?: Record<number, number[]>;
}
