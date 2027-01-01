import { errorDiagnostic, OperationError, type ErrorDiagnostic } from '../../core/operation-error';
import { parsePoliticsScenario } from '../scenario/validation';
import type { Chamber, PoliticsScenario } from '../scenario/schema';
import { readPoliticsDraft } from '../files/draft';
import { inspectPoliticsFile, readPoliticsScenarioFile } from '../files/metadata';
import type { VoteEffectClient } from './client';
import type { VoteEffectProgress } from './execution';
import type { VoteEffectHandoff } from './handoff';
import type { VoteEffectCatalogue } from './types';
import type { VoteEffectSessionView, VoteEffectSessionSummary } from './session';
import type { VoteEffectEvidencePage } from './store';
import type { CentralBallotCounts } from '../generation/types';
import { centralVoteEffectIncrement } from './central-preview';
import { MAX_POLITICS_SIMULATIONS } from '../execution/simulation-limits';
import { chooseVoteEffectDestination, defaultVoteEffectForm, voteEffectFormErrors, voteEffectFormSelection,
  voteEffectPageKey, voteEffectPageOwner, voteEffectPhaseLabel, voteEffectViewSummary, type VoteEffectForm, type VoteEffectFields } from './page-model';

type Runtime = Pick<VoteEffectClient, 'inspect' | 'prepare' | 'start' | 'resume' | 'load' | 'index' | 'delete' | 'evidence' | 'storage' | 'cancel' | 'close'>;
export type VoteEffectPageOperation = 'restore' | 'source' | 'estimate' | 'run' | 'resume' | 'load' | 'delete' | 'storage' | 'evidence' | 'save' | 'export';
export interface VoteEffectPageFailure { operation: VoteEffectPageOperation; diagnostic: ErrorDiagnostic }
interface Ports {
  runtime: Runtime; storage: Pick<Storage, 'getItem' | 'setItem'>;
  changed(): void; selected(id: string): void; uuid(): string;
}
/** Event-driven page orchestration; derived views/preferences never call runtime.
 * Persisted analyses use a stable local workspace owner, independent of draft storage. */
export class VoteEffectPageController {
  ready = false; busy = false; cancelling = false; disposed = false;
  scenario: PoliticsScenario | null = null; catalogue: VoteEffectCatalogue | null = null; sourceLabel = '';
  form = defaultVoteEffectForm(); fields: VoteEffectFields = {};
  selected = ''; viewed: VoteEffectSessionView | null = null; sessions: VoteEffectSessionSummary[] = [];
  status = 'Scegli uno scenario'; progress: VoteEffectProgress | null = null; note = '';
  error: VoteEffectPageFailure | null = null; storageError: VoteEffectPageFailure | null = null;
  persistence: 'persistent' | 'temporary' = 'persistent';
  preferences: Record<string, Record<string, number>> = {};
  evidence: VoteEffectEvidencePage | null = null; evidencePhase: 'planning' | 'analysis' = 'analysis';
  evidenceLoading = false;
  private epoch = 0; private readEpoch = 0;
  private inputEpoch = 0;
  private central?: { scenario: PoliticsScenario; ballots: CentralBallotCounts[] };
  private preparedFor?: { scenario: PoliticsScenario; simulations: number };
  get incrementPreview() {
    const selection = this.scenario && this.catalogue && voteEffectFormSelection(this.scenario, this.catalogue, this.form);
    if (!selection || this.central?.scenario !== this.scenario || !Number.isSafeInteger(this.form.simulations) || this.form.simulations < 1 || this.form.simulations > MAX_POLITICS_SIMULATIONS) return null;
    return centralVoteEffectIncrement(selection, this.central.ballots, this.form.simulations);
  }
  constructor(private readonly ports: Ports) { this.status = 'Scegli uno scenario'; }
  private changed() { if (!this.disposed) this.ports.changed(); }
  private fail(operation: VoteEffectPageOperation, e: unknown) {
    this.error = { operation, diagnostic: errorDiagnostic(e, `VOTE_EFFECT_${operation.toUpperCase()}_FAILED`) };
  }
  private save() {
    try {
      this.ports.storage.setItem(voteEffectPageKey, JSON.stringify({ version: 1, scenario: this.scenario, sourceLabel: this.sourceLabel,
        form: this.form, selected: this.selected, preferences: this.preferences }));
      if (this.storageError?.operation === 'save') this.storageError = null;
    } catch (e) { this.storageError = { operation: 'save', diagnostic: errorDiagnostic(e, 'VOTE_EFFECT_PAGE_STORAGE_FAILED') }; }
  }
  private selectId(id: string) { this.selected = id; this.ports.selected(id); this.save(); }
  private async refreshIndex() {
    try {
      this.sessions = await this.ports.runtime.index(voteEffectPageOwner);
      if (this.storageError?.operation === 'restore') this.storageError = null;
    } catch (e) { this.storageError = { operation: 'restore', diagnostic: errorDiagnostic(e, 'VOTE_EFFECT_INDEX_FAILED') }; }
  }
  private attach(v: VoteEffectSessionView) {
    this.viewed = v; this.selected = v.id; this.evidence = null;
    const savedWeights = this.preferences[v.request.key];
    if (savedWeights) this.preferences = { ...this.preferences, [v.request.key]: Object.fromEntries(
      v.layout.units.filter(u => Object.hasOwn(savedWeights, u.id)).map(u => [u.id, savedWeights[u.id]])) };
    this.sessions = [voteEffectViewSummary(v), ...this.sessions.filter(s => s.id !== v.id)];
    this.status = voteEffectPhaseLabel(v.phase); this.save();
  }
  async initialize(id: string | null, handoff?: VoteEffectHandoff) {
    try {
      const text = this.ports.storage.getItem(voteEffectPageKey);
      if (text) {
        const saved = JSON.parse(text);
        if (saved?.version !== 1) throw new Error('Unsupported vote-effect page state');
        this.scenario = saved.scenario ? parsePoliticsScenario(saved.scenario) : null;
        this.sourceLabel = typeof saved.sourceLabel === 'string' ? saved.sourceLabel : '';
        this.selected = typeof saved.selected === 'string' ? saved.selected : '';
        const f = saved.form;
        if (f && ['joint', 'camera', 'senato'].includes(f.mode) && ['automatic', 'manual'].includes(f.increment)) {
          this.form = { ...defaultVoteEffectForm(), mode: f.mode, increment: f.increment,
            simulations: Number.isSafeInteger(f.simulations) ? f.simulations : 1000,
            votes: Number.isSafeInteger(f.votes) ? f.votes : 100,
            camera: typeof f.camera === 'string' ? f.camera : '', senato: typeof f.senato === 'string' ? f.senato : '' };
        }
        if (saved.preferences && typeof saved.preferences === 'object') for (const [key, weights] of Object.entries(saved.preferences)) {
          if (/^[a-f0-9]{64}$/.test(key) && weights && typeof weights === 'object')
            this.preferences[key] = Object.fromEntries(Object.entries(weights).filter(([, w]) => Number.isInteger(w) && Number(w) >= -2 && Number(w) <= 2));
        }
      }
    } catch (e) { this.fail('restore', e); }
    await this.refreshIndex();
    if (this.disposed) return;
    this.ready = true; this.changed();
    if (handoff) { this.newAnalysis(); await this.useScenario(handoff.scenario, handoff.label); }
    else {
      const target = id ?? this.selected;
      if (this.scenario && !this.disposed) await this.inspect(this.scenario, this.sourceLabel, true);
      if (target && !this.disposed) await this.load(target);
    }
  }
  private async inspect(value: unknown, label: string, restore = false) {
    if (this.busy || this.disposed) return;
    const token = ++this.epoch;
    this.busy = true; this.cancelling = false; this.error = null; this.fields = {}; this.catalogue = null;
    this.central = undefined; this.preparedFor = undefined;
    this.status = 'Verifica dello scenario'; this.progress = null; this.changed();
    try {
      const scenario = parsePoliticsScenario(value), info = await this.ports.runtime.inspect(scenario);
      if (this.disposed || token !== this.epoch || this.cancelling) return;
      this.scenario = info.snapshot.scenario; this.sourceLabel = label; this.catalogue = info.catalogue;
      if (!restore) this.form = { ...this.form, mode: scenario.renewal, camera: '', senato: '' };
      else if (scenario.renewal !== 'joint') this.form = { ...this.form, mode: scenario.renewal };
      this.status = 'Scenario verificato · calcolo non avviato'; this.save();
    } catch (e) { if (!this.disposed && token === this.epoch && !this.cancelling) { this.fail('source', e); this.status = 'Scenario non caricato'; } }
    finally { if (token === this.epoch) { this.busy = false; this.cancelling = false; this.changed(); } }
  }
  async useScenario(value: unknown, label: string) { ++this.inputEpoch; await this.inspect(value, label); }
  async useCurrentDraft() {
    try {
      const s = readPoliticsDraft(this.ports.storage);
      if (!s) throw new OperationError('VOTE_EFFECT_NO_DRAFT', 'No current politics scenario is saved');
      await this.useScenario(s, 'Copia dello scenario corrente');
    } catch (e) { this.fail('source', e); this.changed(); }
  }
  async importFile(file: File) {
    const token = ++this.inputEpoch;
    try {
      const metadata = await inspectPoliticsFile(file);
      if (metadata.kind !== 'politics-scenario') throw new OperationError('VOTE_EFFECT_SCENARIO_REQUIRED', 'Import a politics scenario file, not a result archive');
      if (this.disposed || token !== this.inputEpoch || this.busy) return;
      const s = await readPoliticsScenarioFile(file);
      if (!this.disposed && token === this.inputEpoch && !this.busy) await this.inspect(s, `File: ${file.name}`);
    }
    catch (e) { if (!this.disposed && token === this.inputEpoch) { this.fail('source', e); this.changed(); } }
  }
  newAnalysis() {
    if (this.busy) return;
    ++this.readEpoch; ++this.inputEpoch; this.viewed = null; this.evidence = null; this.error = null; this.progress = null;
    this.selectId(''); this.status = 'Configura una nuova analisi'; this.changed();
  }
  changeForm(patch: Partial<VoteEffectForm>) {
    if (this.busy) return;
    this.form = { ...this.form, ...patch }; this.fields = {}; this.save(); this.changed();
  }
  chooseDestination(ch: Chamber, key: string) {
    if (this.busy || !this.catalogue) return;
    this.form = chooseVoteEffectDestination(this.catalogue, this.form, ch, key); this.fields = {}; this.save(); this.changed();
  }
  setPreference(unit: string, weight: number) {
    const v = this.viewed;
    if (!v || !v.layout.units.some(u => u.id === unit) || !Number.isInteger(weight) || weight < -2 || weight > 2) return;
    this.preferences = { ...this.preferences, [v.request.key]: { ...this.preferences[v.request.key], [unit]: weight } };
    this.save(); this.changed();
  }
  private receive(token: number, p: VoteEffectProgress, id: string) {
    if (this.disposed || token !== this.epoch || this.cancelling) return;
    this.progress = p;
    this.status = ({ preparation: 'Preparazione del modello', planning: 'Pianificazione dell’incremento', analysis: 'Confronto degli scrutini' })[p.phase];
    if (p.phase !== 'preparation' && this.selected !== id) { this.viewed = null; this.selectId(id); }
    this.changed();
  }
  private async execute(operation: 'run' | 'resume', id: string, task: (token: number) => Promise<VoteEffectSessionView | null>) {
    if (this.busy || this.disposed) return;
    const token = ++this.epoch; ++this.readEpoch;
    ++this.inputEpoch;
    this.busy = true; this.cancelling = false; this.error = null; this.progress = null; this.evidence = null;
    this.status = operation === 'run' ? 'Preparazione del modello' : 'Ripresa dell’analisi'; this.changed();
    try {
      const result = await task(token);
      if (this.disposed || token !== this.epoch) return;
      if (result) { this.selectId(result.id); this.attach(result); }
      else this.status = 'Preparazione annullata';
    } catch (e) {
      if (this.disposed || token !== this.epoch) return;
      if (!this.cancelling) { this.fail(operation, e); this.status = 'Calcolo interrotto'; }
      else this.status = 'Calcolo annullato';
      if (this.selected === id) try { this.attach(await this.ports.runtime.load(id, voteEffectPageOwner)); }
      catch { /* The operation diagnostic remains authoritative if no session was created. */ }
    } finally {
      if (!this.disposed && token === this.epoch) {
        await this.refreshIndex();
        this.busy = false; this.cancelling = false; this.changed();
      }
    }
  }
  async estimateIncrement() {
    if (this.busy || this.disposed) return;
    this.fields = voteEffectFormErrors(this.scenario, this.catalogue, this.form); this.changed();
    if (Object.keys(this.fields).length || !this.scenario) return;
    if (this.central?.scenario === this.scenario) {
      this.status = 'Stima centrale di h aggiornata · analisi non avviata'; this.changed(); return;
    }
    const token = ++this.epoch, scenario = this.scenario, simulations = this.form.simulations;
    this.busy = true; this.cancelling = false; this.error = null; this.progress = null;
    this.preparedFor = undefined; this.status = 'Preparazione della stima centrale di h'; this.changed();
    try {
      const prepared = await this.ports.runtime.prepare(scenario, simulations, undefined, p => {
        if (!this.disposed && token === this.epoch && !this.cancelling) { this.progress = p; this.changed(); }
      }, true);
      if (this.disposed || this.cancelling || token !== this.epoch) return;
      if (!prepared.centralBallots) throw new Error('VOTE_EFFECT_MISSING_CENTRAL_PREVIEW');
      this.central = { scenario, ballots: prepared.centralBallots };
      this.preparedFor = { scenario, simulations };
      this.note = prepared.note ?? prepared.preparation.note ?? ''; this.persistence = prepared.persistence;
      this.status = 'Stima centrale di h disponibile · analisi non avviata';
    } catch (e) {
      if (!this.disposed && token === this.epoch && !this.cancelling) { this.fail('estimate', e); this.status = 'Stima centrale non disponibile'; }
    } finally {
      if (!this.disposed && token === this.epoch) {
        if (this.cancelling) this.status = 'Stima centrale annullata';
        this.busy = false; this.cancelling = false; this.progress = null; this.changed();
      }
    }
  }
  async run() {
    if (this.busy || this.disposed) return;
    this.fields = voteEffectFormErrors(this.scenario, this.catalogue, this.form); this.changed();
    if (Object.keys(this.fields).length || !this.scenario || !this.catalogue) return;
    const scenario = structuredClone(this.scenario), f = { ...this.form }, selection = voteEffectFormSelection(scenario, this.catalogue, f)!;
    const id = this.ports.uuid();
    await this.execute('run', id, async token => {
      const reused = this.preparedFor?.scenario === this.scenario && this.preparedFor.simulations === f.simulations;
      this.preparedFor = undefined;
      const prepared = reused ? null : await this.ports.runtime.prepare(scenario, f.simulations, undefined, p => this.receive(token, p, id));
      if (this.disposed || this.cancelling || token !== this.epoch) return null;
      if (prepared) { this.note = prepared.note ?? prepared.preparation.note ?? ''; this.persistence = prepared.persistence; }
      return this.ports.runtime.start({ id, owner: voteEffectPageOwner, mode: f.mode, destinations: selection.destinations.map(d => d.location),
        increment: f.increment === 'automatic' ? { kind: 'automatic' } : { kind: 'manual', votes: f.votes } }, p => this.receive(token, p, id));
    });
  }
  async resume() {
    if (!this.viewed) return;
    const id = this.viewed.id;
    this.preparedFor = undefined;
    await this.execute('resume', id, token => this.ports.runtime.resume(id, voteEffectPageOwner, p => this.receive(token, p, id)));
  }
  async cancel() {
    if (!this.busy || this.cancelling) return;
    this.cancelling = true; this.status = 'Annullamento · conservazione dei dati salvati'; this.changed();
    try { await this.ports.runtime.cancel(); }
    catch (e) { if (!this.disposed) { this.fail('run', e); this.changed(); } }
  }
  async load(id: string) {
    if (this.busy || this.disposed || !id) return;
    const token = ++this.readEpoch;
    this.busy = true; this.error = null; this.viewed = null; this.evidence = null; this.progress = null; this.selectId(id);
    this.status = 'Caricamento dell’analisi salvata'; this.changed();
    try {
      const v = await this.ports.runtime.load(id, voteEffectPageOwner);
      if (!this.disposed && token === this.readEpoch) this.attach(v);
    } catch (e) { if (!this.disposed && token === this.readEpoch) { this.fail('load', e); this.status = 'Analisi richiesta non disponibile in questo browser'; } }
    finally { if (!this.disposed && token === this.readEpoch) { this.busy = false; this.changed(); } }
  }
  async deleteViewed() {
    if (this.busy || !this.viewed) return;
    const id = this.viewed.id, key = this.viewed.request.key; this.busy = true; this.error = null; this.changed();
    try {
      await this.ports.runtime.delete(id, voteEffectPageOwner);
      if (this.disposed) return;
      delete this.preferences[key]; this.sessions = this.sessions.filter(s => s.id !== id);
      this.viewed = null; this.evidence = null; this.selectId(''); this.status = 'Analisi eliminata';
    } catch (e) { if (!this.disposed) this.fail('delete', e); }
    finally { this.busy = false; this.changed(); }
  }
  async switchStorage(temporary: boolean) {
    if (this.busy) return;
    this.busy = true; this.error = null; this.progress = null; this.changed();
    this.preparedFor = undefined;
    try {
      await this.ports.runtime.storage(temporary ? 'temporary' : 'persistent', temporary && this.viewed ? { id: this.viewed.id, owner: voteEffectPageOwner } : undefined);
      if (this.disposed) return;
      this.persistence = temporary ? 'temporary' : 'persistent';
      await this.refreshIndex();
      if (this.disposed) return;
      if (this.selected && this.sessions.some(s => s.id === this.selected)) {
        const view = await this.ports.runtime.load(this.selected, voteEffectPageOwner);
        if (this.disposed) return;
        this.attach(view);
      }
      else { this.viewed = null; this.selectId(''); }
      this.status = temporary ? 'Modalità temporanea attiva' : 'Copia salvata ripristinata';
    } catch (e) { if (!this.disposed) this.fail('storage', e); }
    finally { this.busy = false; this.changed(); }
  }
  async loadEvidence(phase: 'planning' | 'analysis', after = 0) {
    if (this.busy || !this.viewed || this.evidenceLoading) return;
    const token = this.readEpoch, id = this.viewed.id; this.evidenceLoading = true; this.changed();
    try {
      const result = await this.ports.runtime.evidence(id, voteEffectPageOwner, phase, after, 32);
      if (!this.disposed && token === this.readEpoch) { this.evidencePhase = phase; this.evidence = result; }
    } catch (e) { if (!this.disposed && token === this.readEpoch) this.fail('evidence', e); }
    finally { this.evidenceLoading = false; this.changed(); }
  }
  dispose() { this.disposed = true; ++this.epoch; ++this.readEpoch; ++this.inputEpoch; void this.ports.runtime.close(); }
}
