import type { ElectionKind } from './election-types';
import type { Scenario } from './scenario-types';
import type { SimulationResult } from './simulation-result';

export interface SimulationRequest {
  computeWorkers?: number;
  resultId?: string;
  resultOwner?: string;
  basePath?: string;
  kind: ElectionKind;
  scenario: Scenario | import('../politics/reform-2026/generation-types').ReformGenerationScenario | import('../politics/reform-2026/vote-share/release').ReleasedScenario;
  fast?: {packets: import('../politics/reform-2026/vote-share/fit-types').GenerationPacket[]; file:import('../politics/reform-2026/vote-share/checkpoint').PortableFitFile};
  electionDate: string;
  simulations: number;
  seed: string;
  dataVersion: string;
  scrutinyAlgorithmId?: string;
}

export interface SimulationProgress {
  type: 'progress';
  phase: 'validate' | 'prepare' | 'simulate' | 'scrutinize' | 'summarize';
  completed: number;
  total: number;
  elapsedMs: number;
}
export type SimulationWorkerMessage = SimulationProgress | SimulationResult;
