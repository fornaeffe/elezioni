import type { ElectionKind } from './election-types';

export interface ScrutinyWarning {
  code: string;
  electionKind: ElectionKind;
  simulationId?: number;
  severity?: 'info' | 'warning' | 'error';
  message: string;
  lawReference?: string;
  todoReference?: string;
  chamber?: 'camera' | 'senato';
  interpretationId?: string;
  seatId?: string;
  drawContextId?: string;
  /** Absence in older archives does not imply global scope. */
  scope?: 'global' | 'simulation' | 'execution';
  occurrences?: number;
  reason?: string;
  details?: import('./diagnostic-details').DiagnosticDetails;
}
