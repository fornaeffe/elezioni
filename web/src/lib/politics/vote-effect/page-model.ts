import type { Chamber, PoliticsScenario } from '../scenario/schema';
import { locationKey } from '../scenario/validation';
import { MAX_POLITICS_SIMULATIONS } from '../execution/simulation-limits';
import { requireVoteEffectIncrement } from './planning';
import { selectVoteEffectDestinations, voteEffectCounterparts } from './geography';
import type { VoteEffectCatalogue, VoteEffectMode, VoteEffectSelection } from './types';
import type { VoteEffectSessionView, VoteEffectSessionSummary } from './session';

export const voteEffectPageKey = 'elezioni:politics:vote-effect:page:v1';
export const voteEffectPageOwner = 'politics-vote-effect-page-v1';
export const chamberName = (c: Chamber) => c === 'camera' ? 'Camera' : 'Senato';
export const incrementPowers = Array.from({ length: 16 }, (_, i) => 10 ** i);
export interface VoteEffectForm {
  simulations: number; mode: VoteEffectMode; camera: string; senato: string;
  increment: 'automatic' | 'manual'; votes: number;
}
export const defaultVoteEffectForm = (): VoteEffectForm => ({ simulations: 1000, mode: 'joint', camera: '', senato: '', increment: 'automatic', votes: 100 });
export type VoteEffectFields = Partial<Record<'source' | 'simulations' | 'camera' | 'senato' | 'increment', string>>;
export function voteEffectFormSelection(s: PoliticsScenario, catalogue: VoteEffectCatalogue, form: VoteEffectForm) {
  const active = form.mode === 'joint' ? ['camera', 'senato'] as const : [form.mode];
  const destinations = active.map(ch => catalogue.destinations.find(d => d.location.chamber === ch && locationKey(d.location) === form[ch])?.location);
  if (destinations.some(d => !d)) return null;
  try { return selectVoteEffectDestinations(s, catalogue, destinations.filter(d => d !== undefined), form.mode); }
  catch { return null; }
}
export function voteEffectFormErrors(s: PoliticsScenario | null, catalogue: VoteEffectCatalogue | null, form: VoteEffectForm): VoteEffectFields {
  const errors: VoteEffectFields = {};
  if (!s || !catalogue) errors.source = 'Carica e verifica uno scenario politico prima di avviare l’analisi.';
  if (!Number.isSafeInteger(form.simulations) || form.simulations < 1 || form.simulations > MAX_POLITICS_SIMULATIONS)
    errors.simulations = `Indica un numero intero fra 1 e ${MAX_POLITICS_SIMULATIONS.toLocaleString('it-IT')}.`;
  if (form.increment === 'manual') try { requireVoteEffectIncrement(form.votes); }
  catch { errors.increment = 'L’incremento deve essere una potenza intera di dieci: 1, 10, 100, 1.000, …'; }
  if (s && catalogue) {
    const active = form.mode === 'joint' ? ['camera', 'senato'] as const : [form.mode];
    for (const ch of active) if (!catalogue.destinations.some(d => d.location.chamber === ch && locationKey(d.location) === form[ch]))
      errors[ch] = `Scegli un collegio per la ${chamberName(ch)}.`;
    const selection = voteEffectFormSelection(s, catalogue, form);
    if (!active.some(ch => errors[ch]) && !selection) errors.senato = 'Scegli collegi con una geografia comunale in comune.';
    else if (selection && !selection.alternatives.some(a => !a.issues.length))
      errors.source = 'Nessuna lista è votabile in tutti i collegi selezionati. Cambia collegi o ramo dell’intervento.';
  }
  return errors;
}
export function chooseVoteEffectDestination(catalogue: VoteEffectCatalogue, form: VoteEffectForm, ch: Chamber, key: string): VoteEffectForm {
  const next = { ...form, [ch]: key };
  if (form.mode !== 'joint' || !key) return next;
  const chosen = catalogue.destinations.find(d => locationKey(d.location) === key);
  if (!chosen) return next;
  const other = ch === 'camera' ? 'senato' : 'camera', counterparts = voteEffectCounterparts(catalogue, chosen.location);
  if (counterparts.suggested) next[other] = locationKey(counterparts.suggested);
  else if (!counterparts.candidates.some(d => locationKey(d.location) === next[other])) next[other] = '';
  return next;
}
export function voteEffectSenateChoices(catalogue: VoteEffectCatalogue, form: VoteEffectForm) {
  const anchor = form.mode === 'joint' && catalogue.destinations.find(d => locationKey(d.location) === form.camera);
  return anchor ? voteEffectCounterparts(catalogue, anchor.location).candidates : catalogue.destinations.filter(d => d.location.chamber === 'senato');
}
export function voteEffectAvailability(selection: VoteEffectSelection, s: PoliticsScenario) {
  return selection.alternatives.map(a => ({ id: a.listId, name: s.subjects.lists.find(l => l.id === a.listId)!.name,
    reason: a.issues.map(i => i.reason === 'aggregate-other' ? 'Categoria aggregata, non una lista votabile'
      : `${i.reason === 'not-filed' ? 'Non presentata' : 'Presentata soltanto in parte'} · ${chamberName(i.chamber!)}`).join('; ') }));
}
export function voteEffectPhaseLabel(phase: VoteEffectSessionSummary['phase']) {
  return ({ planning: 'Pianificazione interrotta', analysis: 'Analisi interrotta', complete: 'Completata', blocked: 'Intervento non applicabile' })[phase];
}
export function voteEffectViewSummary(v: VoteEffectSessionView): VoteEffectSessionSummary {
  return { id: v.id, name: v.request.snapshot.scenario.name, law: v.layout.law, phase: v.phase,
    updatedAt: v.updatedAt, requested: v.layout.requested, planningCompleted: v.planning.completed, processed: v.statistics?.processed ?? 0 };
}
