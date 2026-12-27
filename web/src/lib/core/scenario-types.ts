import type { ElectionKind } from './election-types';
import type { ListKind } from './list-kind';

export interface ScenarioList {
  /** Absent in older scenarios: retain their unrestricted historical behavior. */
  filing?: { camera: string[]; senato: string[] };
  minorityRegion?: string;
  kind?: ListKind;
  id: string;
  name: string;
  coalition: string | null;
  color: string;
  startingShare: number;
  shareOverride: boolean;
}

export interface ScenarioCoalition {
  id: string;
  name: string;
  color: string;
}

export type ScenarioDefaultSourceKind = 'bundled' | 'last-election' | 'manual';

export interface ScenarioDefaultSource {
  notes?: string[];
  kind: ScenarioDefaultSourceKind;
  electionKind: ElectionKind;
  territory: string;
  dataVersion: string;
  snapshotId?: string;
}

export type ScenarioGlobalShareMode = 'mean';

export type ScenarioListCorrespondenceSource = 'bundled' | 'manual';

export interface ScenarioListCorrespondence {
  id: string;
  futureList: string;
  pastElection: string;
  pastDate: string;
  pastList: string;
  factor: number;
  source: ScenarioListCorrespondenceSource;
}

export type ScenarioLocalShareOverrideScope = 'municipality' | 'province' | 'region';

export interface ScenarioLocalShareOverride {
  id: string;
  scope: ScenarioLocalShareOverrideScope;
  locationCode: string;
  list: string;
  startingShare: number;
}

export type ScenarioCandidateTemplateRamo = 'camera' | 'senato';
export type ScenarioCandidateTemplateKind = 'uninominal' | 'plurinominal';

export interface ScenarioCandidateTemplate {
  id: string;
  ramo: ScenarioCandidateTemplateRamo;
  kind: ScenarioCandidateTemplateKind;
  candidateName: string;
  birthDate: string | null;
  coalition?: string | null;
  uninominalCode?: string | null;
  list?: string | null;
  plurinominalCode?: string | null;
  candidateNumber?: number | null;
  minority?: boolean | null;
}

export type ScenarioPlurinominalCandidacyCountShares = [number, number, number, number, number];

export interface ScenarioCandidateGeneration {
  uninominalToPlurinominalShare: number;
  plurinominalCandidacyCountShares: ScenarioPlurinominalCandidacyCountShares;
}

export interface Scenario {
  id: string;
  name: string;
  electionDate: string;
  defaultSource: ScenarioDefaultSource;
  globalShareMode: ScenarioGlobalShareMode;
  abstentionShare: number;
  abstentionOverride: boolean;
  lists: ScenarioList[];
  coalitions: ScenarioCoalition[];
  listCorrespondences: ScenarioListCorrespondence[];
  localShareOverrides: ScenarioLocalShareOverride[];
  candidateTemplates: ScenarioCandidateTemplate[];
  candidateGeneration: ScenarioCandidateGeneration;
}
