import { cellsWarning, storedRows } from './result-store';
import type { StoredResult } from './result-record-types';
import { createMessageSummary, diagnosticEvent, diagnosticScope, diagnosticTableIndex, type DiagnosticFilter, type DiagnosticGroupCounts } from './diagnostic-messages';
import { diagnosticCopy, diagnosticMatcher } from '../results/diagnostic-copy';
import type { ScrutinyWarning } from './diagnostics';

async function* messages(record: StoredResult) {
  const index = diagnosticTableIndex(record.result.storage!.tables);
  if (index >= 0) {
    const { columns } = record.result.storage!.tables[index];
    // The global seat-source notice is written before the first simulation's
    // events. Older runs can also carry a copy of the provisional notice per chamber.
    let hasProvisionalSeatSource = false;
    for await (const cells of storedRows(record.id, index, { prefetch: true })) {
      const event = diagnosticEvent(cells, columns);
      if (event.details?.kind === 'R26_SEAT_SOURCE' && event.details.method === 'census' && diagnosticScope(event) === 'global')
        hasProvisionalSeatSource = true;
      if (hasProvisionalSeatSource && event.code === 'I08_PROVISIONAL_SEATS') continue;
      yield event;
    }
  }
  // Raw warnings preserve execution failures (including imported ones) and are
  // independent of the manifest's deliberately short information preview.
  const seenExecution = new Set<string>();
  for await (const cells of storedRows(record.id, -1, { prefetch: true })) {
    const w = cellsWarning(cells), scope = diagnosticScope(w);
    if (scope === 'execution') { seenExecution.add(JSON.stringify(w)); yield w; }
  }
  for (const w of record.result.warnings) if (diagnosticScope(w) === 'execution' && !seenExecution.has(JSON.stringify(w))) yield w;
}
const pageOffset = (offset = 0) => {
  if (!Number.isSafeInteger(offset) || offset < 0) throw new Error('Invalid diagnostic page');
  return offset;
};
export async function storedMessageSummary(record: StoredResult, filter: DiagnosticFilter = {}, offset = 0) {
  const summary = createMessageSummary(record.result.benchmark.simulations, record.result.storage!.completedSimulations, diagnosticMatcher(filter));
  for await (const w of messages(record)) summary.add(w);
  const page = summary.finish(pageOffset(offset));
  return { ...page, groups: page.groups.map(group => {
    const { title, description } = diagnosticCopy(group.code);
    return { ...group, title, description };
  }) };
}
export type MessageSummary = Awaited<ReturnType<typeof storedMessageSummary>>;
export async function storedMessageContext(record: StoredResult, filter: DiagnosticFilter = {}, offset = 0, general = false) {
  const rows: ScrutinyWarning[] = []; let total = 0;
  const matches = diagnosticMatcher(filter);
  const groupKeys = new Set<string>();
  pageOffset(offset);
  // Three streaming passes give general failures/warnings priority over compact
  // information notes without retaining every condition in an array.
  for (const severity of general ? ['error', 'warning', 'info'] : ['']) {
    for await (const w of messages(record)) {
      if (general ? diagnosticScope(w) === 'simulation' || (w.severity ?? 'warning') !== severity : diagnosticScope(w) !== 'simulation' || !matches(w)) continue;
      if (general) groupKeys.add(JSON.stringify([severity, w.code]));
      if (total >= offset && rows.length < 50) rows.push(w);
      total++;
    }
  }
  const severityCounts: DiagnosticGroupCounts = { error: 0, warning: 0, info: 0 };
  for (const key of groupKeys) severityCounts[JSON.parse(key)[0] as keyof DiagnosticGroupCounts]++;
  return { rows, total, ...(general ? { severityCounts } : {}) };
}
/** No all-ID Set or array: committed event order is ascending by simulation.
 * Duplicates in one run do not advance the cursor. */
export async function* storedMessageIds(record: StoredResult, filter: DiagnosticFilter = {}) {
  const matches = diagnosticMatcher(filter);
  let last = 0, previous = 0;
  for await (const w of messages(record)) {
    if (diagnosticScope(w) !== 'simulation' || w.simulationId === undefined) continue;
    if (!Number.isSafeInteger(w.simulationId) || w.simulationId < 1 || w.simulationId < previous || w.simulationId > record.result.storage!.completedSimulations) throw new Error('Invalid diagnostic simulation order/coverage');
    previous = w.simulationId;
    if (!matches(w)) continue;
    if (w.simulationId !== last) yield w.simulationId;
    last = w.simulationId;
  }
}
export async function storedMessageIdPage(record: StoredResult, filter: DiagnosticFilter = {}, offset = 0) {
  pageOffset(offset); const ids: number[] = []; let total = 0;
  for await (const id of storedMessageIds(record, filter)) { if (total >= offset && ids.length < 50) ids.push(id); total++; }
  return { ids, total };
}
