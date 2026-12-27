import type { Scenario } from './scenario-types';
import type { ReformGenerationScenario } from '../politics/reform-2026/generation-types';
import type { ReleasedScenario } from '../politics/reform-2026/vote-share/release';
import type { PoliticsScenario } from '../politics/scenario/schema';

/** Scenario payloads supported by application result archives. */
export type ExportScenario = Scenario | ReformGenerationScenario | ReleasedScenario | PoliticsScenario;
