import type { ResultTable } from '../../core/result-table';
import type { VoteEffectSessionView } from './session';
import type { VoteEffectBounds, VoteEffectScope } from './types';
import { voteEffectPerVote, voteEffectScores } from './presentation';
import { chamberName } from './page-model';

export const voteEffectListName = (v: VoteEffectSessionView, id: string) => v.request.snapshot.scenario.subjects.lists.find(l => l.id === id)?.name ?? id;
export function voteEffectScopeName(scope: VoteEffectScope) {
  return scope.kind === 'local' ? `Locale · ${chamberName(scope.chambers[0])} · ${scope.destination.name}`
    : scope.id === 'national:total' ? 'Nazionale · Totale dei rami rinnovati' : `Nazionale · ${chamberName(scope.chambers[0])}`;
}
const decimal = new Intl.NumberFormat('it-IT', { maximumSignificantDigits: 4 });
const percentage = new Intl.NumberFormat('it-IT', { style: 'percent', maximumSignificantDigits: 4 });
export const formatVoteEffectNumber = (n: number) => decimal.format(n === 0 ? 0 : n);
export function formatVoteEffectBounds(b: VoteEffectBounds, percent = false) {
  const fmt = (n: number) => (percent ? percentage : decimal).format(n === 0 ? 0 : n);
  return b.lower === b.upper ? fmt(b.lower) : `[${fmt(b.lower)}; ${fmt(b.upper)}]`;
}
export function voteEffectRows(v: VoteEffectSessionView, listId: string, scopeId: string) {
  const stats = v.statistics, alternative = stats?.alternatives.find(a => a.listId === listId);
  const scope = v.layout.scopes.findIndex(s => s.id === scopeId);
  if (!stats || !alternative || scope < 0) return [];
  return v.layout.cells.flatMap((cell, index) => cell.scope !== scope ? [] : [{
    unit: v.layout.units[cell.unit], ...alternative.measures[index],
    perVote: voteEffectPerVote(alternative.measures[index].mean, stats.increment),
  }]);
}
export function voteEffectUtilityRows(v: VoteEffectSessionView, weights: Readonly<Record<string, number>>) {
  if (!v.statistics) return [];
  const total = voteEffectScores(v.layout, v.statistics, weights);
  const components = Object.keys(v.layout.chamberSeats).map(ch => ({ chamber: ch,
    scores: voteEffectScores(v.layout, v.statistics!, weights, `national:${ch}`) }));
  return total.map(row => ({ ...row, name: voteEffectListName(v, row.listId),
    components: components.map(c => ({ chamber: c.chamber, score: c.scores.find(s => s.listId === row.listId)!.score })) }));
}
/** Spreadsheet export is table-oriented and includes all alternatives/scopes.
 * It is not a replay archive and makes no claim to contain regenerated inputs. */
export function voteEffectResultTables(v: VoteEffectSessionView, weights: Readonly<Record<string, number>>): ResultTable[] {
  const info: ResultTable = { name: 'Configurazione dell’analisi', columns: ['Campo', 'Valore'], rows: [
    ['Scenario', v.request.snapshot.scenario.name], ['Impronta scenario', v.request.snapshot.scenarioSha256],
    ['Simulazioni richieste', v.layout.requested], ['Simulazioni confrontate', v.statistics?.processed ?? 0],
    ['Incremento per ramo selezionato', v.statistics?.increment ?? null], ['Politica', v.request.policy.id],
    ['Implementazione analisi', v.binding.implementationId], ['Implementazione modello', v.binding.politicsImplementation],
  ].map(([field, value]) => ({ Campo: field, Valore: value })) };
  const measures: ResultTable = { name: 'Effetti sui seggi', columns: ['Lista votata', 'Ambito', 'Destinatario', 'Aumenti osservati',
    'Diminuzioni osservate', 'P aumento inferiore', 'P aumento superiore', 'P diminuzione inferiore', 'P diminuzione superiore',
    'Media seggi inferiore', 'Media seggi superiore', 'Media per voto inferiore', 'Media per voto superiore', 'Coppie esatte', 'N'], rows: [] };
  for (const a of v.statistics?.alternatives ?? []) for (const scope of v.layout.scopes) for (const row of voteEffectRows(v, a.listId, scope.id))
    measures.rows.push({ 'Lista votata': voteEffectListName(v, a.listId), Ambito: voteEffectScopeName(scope), Destinatario: row.unit.name,
      'Aumenti osservati': row.positive.events, 'Diminuzioni osservate': row.negative.events,
      'P aumento inferiore': row.positive.lower, 'P aumento superiore': row.positive.upper,
      'P diminuzione inferiore': row.negative.lower, 'P diminuzione superiore': row.negative.upper,
      'Media seggi inferiore': row.mean.lower, 'Media seggi superiore': row.mean.upper,
      'Media per voto inferiore': row.perVote.lower, 'Media per voto superiore': row.perVote.upper,
      'Coppie esatte': row.exactPairs, N: v.layout.requested });
  return [info, measures, { name: 'Valutazioni personali', columns: ['Unità', 'Valutazione'],
    rows: v.layout.units.map(u => ({ Unità: u.name, Valutazione: weights[u.id] ?? 0 })) },
  { name: 'Punteggi nazionali per un milione di voti', columns: ['Lista votata', 'Limite inferiore', 'Limite superiore'],
    rows: voteEffectUtilityRows(v, weights).map(r => ({ 'Lista votata': r.name, 'Limite inferiore': r.score.lower, 'Limite superiore': r.score.upper })) }];
}
