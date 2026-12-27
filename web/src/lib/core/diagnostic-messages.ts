import { readDiagnosticDetails } from './diagnostic-details';
import type { ScrutinyWarning } from './diagnostics';

export type DiagnosticSeverity = 'error' | 'warning' | 'info';
export interface DiagnosticFilter {
  severity?: string; code?: string; chamber?: string; text?: string; reason?: string; simulation?: number;
}
export const diagnosticTableName = 'Diagnostic events v2';
const fields = ['simulationId', 'scope', 'code', 'severity', 'message', 'occurrences', 'chamber', 'reason',
  'lawReference', 'todoReference', 'interpretationId', 'seatId', 'drawContextId'] as const;
export const diagnosticColumns = ['Simulation', 'Scope', 'Code', 'Severity', 'Message', 'Occurrences', 'Chamber', 'Reason',
  'Law', 'TODO', 'Interpretation', 'Seat', 'Draw', 'Details'];
export const diagnosticCells = (w: ScrutinyWarning) => [
  ...fields.map(field => w[field] ?? (field === 'occurrences' ? 1 : field === 'severity' ? 'warning' :
    field === 'scope' && w.simulationId !== undefined ? 'simulation' : null)),
  w.details ? JSON.stringify(w.details) : null,
];
export function validateDiagnosticTable(name: string, columns: readonly string[]) {
  if (name.startsWith('Diagnostic events ') && name !== diagnosticTableName)
    throw new Error('Versione dei messaggi non supportata. Converti l’archivio con migrate:politics.');
  if (name === diagnosticTableName && (columns.length !== diagnosticColumns.length ||
      !diagnosticColumns.every(column => columns.includes(column))))
    throw new Error('Invalid diagnostic columns');
}
export function diagnosticTableIndex(tables: readonly { name: string; columns: readonly string[] }[]) {
  let index = -1;
  for (const [i, table] of tables.entries()) {
    validateDiagnosticTable(table.name, table.columns);
    if (table.name !== diagnosticTableName) continue;
    if (index >= 0) throw new Error('Duplicate diagnostic event table');
    index = i;
  }
  if (index < 0 && tables.some(table => table.name === 'Warnings and errors'))
    throw new Error('Il riepilogo dei messaggi è in un formato precedente al registro delle simulazioni.');
  return index;
}
export function diagnosticEvent(cells: readonly (string | number | boolean | null)[], columns: readonly string[]): ScrutinyWarning {
  const value = Object.fromEntries(fields.flatMap((field, index) => {
    const cell = cells[columns.indexOf(diagnosticColumns[index])];
    return cell == null ? [] : [[field, cell]];
  })) as unknown as ScrutinyWarning;
  if (typeof value.code !== 'string' || !value.code || typeof value.message !== 'string' || !['info', 'warning', 'error'].includes(value.severity ?? 'warning') ||
    !Number.isSafeInteger(value.occurrences ?? 1) || (value.occurrences ?? 1) < 1 ||
    value.simulationId !== undefined && (!Number.isSafeInteger(value.simulationId) || value.simulationId < 1) ||
    value.scope !== undefined && !['global', 'simulation', 'execution'].includes(value.scope) ||
    value.scope === 'simulation' && value.simulationId === undefined || value.scope === 'global' && value.simulationId !== undefined ||
    value.chamber !== undefined && !['camera', 'senato'].includes(value.chamber) ||
    ['reason', 'lawReference', 'todoReference', 'interpretationId', 'seatId', 'drawContextId'].some(key => key in value && typeof value[key as keyof ScrutinyWarning] !== 'string')) {
    throw new Error('Invalid diagnostic event');
  }
  const details = cells[columns.indexOf('Details')];
  if (details != null) {
    if (typeof details !== 'string') throw new Error('Invalid diagnostic details cell');
    value.details = readDiagnosticDetails(JSON.parse(details), value.code);
  }
  return { ...value, electionKind: 'politiche' };
}
export function diagnosticScope(w: ScrutinyWarning): 'global' | 'simulation' | 'execution' | 'unknown' {
  return w.scope ?? (w.simulationId === undefined ? 'unknown' : 'simulation');
}
export interface DiagnosticCount { occurrences: number; simulations: number; lastSimulation: number }
export interface DiagnosticGroup extends DiagnosticCount { code: string; severity: DiagnosticSeverity }
export type DiagnosticGroupCounts = Record<DiagnosticSeverity, number>;
export function diagnosticGroupCounts(warnings: Iterable<ScrutinyWarning>): DiagnosticGroupCounts {
  const groups = new Set<string>();
  for (const warning of warnings) groups.add(JSON.stringify([warning.severity ?? 'warning', warning.code]));
  const counts: DiagnosticGroupCounts = { error: 0, warning: 0, info: 0 };
  for (const key of groups) {
    const severity = JSON.parse(key)[0] as DiagnosticSeverity;
    counts[severity]++;
  }
  return counts;
}
export function createMessageSummary(requested: number, processed: number, matches: (w: ScrutinyWarning) => boolean = () => true) {
  if (!Number.isSafeInteger(requested) || requested < 1 || !Number.isSafeInteger(processed) || processed < 0 || processed > requested) throw new Error('Invalid diagnostic denominator');
  const empty = (): DiagnosticCount => ({ occurrences: 0, simulations: 0, lastSimulation: 0 });
  const groups = new Map<string, DiagnosticGroup>();
  const allGroups = new Map<string, DiagnosticSeverity>();
  const totals = { error: empty(), warning: empty(), info: empty() };
  let lastSimulation = 0;
  function count(target: DiagnosticCount, w: ScrutinyWarning) {
    target.occurrences += w.occurrences ?? 1;
    if (w.simulationId !== undefined) {
      if (!Number.isSafeInteger(w.simulationId) || w.simulationId < 1 || w.simulationId > processed) throw new Error('Invalid diagnostic simulation/coverage');
      if (target.lastSimulation !== w.simulationId) target.simulations++;
      target.lastSimulation = w.simulationId;
    }
  }
  return {
    add(w: ScrutinyWarning) {
      if (diagnosticScope(w) !== 'simulation') return;
      if (w.simulationId !== undefined) {
        if (w.simulationId < lastSimulation) throw new Error('Diagnostic ledger is not in simulation order');
        lastSimulation = w.simulationId;
      }
      const severity = w.severity ?? 'warning', key = JSON.stringify([severity, w.code]);
      allGroups.set(key, severity);
      if (!matches(w)) return;
      const group = groups.get(key) ?? { ...empty(), code: w.code, severity };
      count(group, w); count(totals[severity], w); groups.set(key, group);
    },
    finish(offset = 0) {
      const rank = { error: 0, warning: 1, info: 2 };
      const rows = [...groups.values()].sort((a, b) => rank[a.severity] - rank[b.severity] || b.simulations - a.simulations || b.occurrences - a.occurrences || a.code.localeCompare(b.code));
      const severityCounts: DiagnosticGroupCounts = { error: 0, warning: 0, info: 0 };
      for (const severity of allGroups.values()) severityCounts[severity]++;
      return { requested, processed, totals, severityCounts, groups: rows.slice(offset, offset + 50), groupCount: rows.length };
    }
  };
}
