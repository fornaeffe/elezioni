<script lang="ts">
  import { onMount } from 'svelte';
  import { afterNavigate, replaceState } from '$app/navigation';
  import { page } from '$app/state';
  import { resolve } from '$app/paths';
  import { useAppStatus, type StatusEntry } from '$lib/app-status.svelte';
  import { downloadResultFile, resultTablesToCsv } from '$lib/core/result-export';
  import { errorDiagnostic } from '$lib/core/operation-error';
  import Notice from '$lib/ui/Notice.svelte';
  import { MAX_POLITICS_SIMULATIONS } from '../execution/simulation-limits';
  import { activeGenerator } from '../scenario/registry';
  import { locationKey } from '../scenario/validation';
  import { createVoteEffectClient } from './client';
  import { VoteEffectPageController } from './page-controller';
  import { voteEffectAvailability, voteEffectFormSelection, voteEffectSenateChoices, incrementPowers, chamberName, voteEffectPhaseLabel } from './page-model';
  import { voteEffectPageError } from './page-error';
  import { takeVoteEffectScenario } from './handoff';
  import { formatVoteEffectNumber, voteEffectResultTables } from './result-tables';
  import VoteEffectResults from './VoteEffectResults.svelte';
  import VoteEffectUtility from './VoteEffectUtility.svelte';

  let controller: VoteEffectPageController;
  let revision = $state(0), mounted = $state(false);
  const vm = $derived.by(() => { revision; return mounted ? {
    ready: controller.ready, scenario: controller.scenario, catalogue: controller.catalogue, sourceLabel: controller.sourceLabel,
    form: controller.form, fields: controller.fields, selected: controller.selected, sessions: controller.sessions, result: controller.viewed,
    busy: controller.busy, cancelling: controller.cancelling, status: controller.status, progress: controller.progress, note: controller.note,
    error: controller.error, storageError: controller.storageError, persistence: controller.persistence,
    preferences: controller.preferences, evidence: controller.evidence, evidencePhase: controller.evidencePhase, evidenceLoading: controller.evidenceLoading,
    incrementPreview: controller.incrementPreview,
  } : null; });
  const selection = $derived(vm?.scenario && vm.catalogue ? voteEffectFormSelection(vm.scenario, vm.catalogue, vm.form) : null);
  const availability = $derived(selection && vm?.scenario ? voteEffectAvailability(selection, vm.scenario) : []);
  const error = $derived(vm?.error ? voteEffectPageError(vm.error) : null);
  const storageError = $derived(vm?.storageError ? voteEffectPageError(vm.storageError) : null);
  const status = $derived<StatusEntry>(!vm?.ready ? { state: 'working', label: 'Caricamento delle analisi salvate' }
    : vm.busy ? { state: 'working', label: vm.status, cancel: () => void controller.cancel() }
    : { state: 'ready', label: vm.status });
  const statusId = $props.id();
  useAppStatus({ id: `${statusId}-operation`, get current() { return status; } },
    { id: `${statusId}-error`, get current() { return error; } },
    { id: `${statusId}-storage`, get current() { return storageError; } });
  function updateUrl(id: string) {
    const url = new URL(location.href);
    if (id) url.searchParams.set('analysis', id); else url.searchParams.delete('analysis');
    replaceState(url, page.state);
  }
  afterNavigate(() => {
    if (!mounted || !controller.ready) return;
    const id = page.url.searchParams.get('analysis');
    if (id && id !== controller.selected && !controller.busy) void controller.load(id);
  });
  onMount(() => {
    controller = new VoteEffectPageController({ runtime: createVoteEffectClient(resolve('/').replace(/\/$/, '')), storage: localStorage,
      changed: () => revision++, selected: updateUrl, uuid: () => crypto.randomUUID() });
    mounted = true;
    void controller.initialize(page.url.searchParams.get('analysis'), takeVoteEffectScenario());
    return () => controller.dispose();
  });
  function exportCsv() {
    if (!vm?.result) return;
    try { downloadResultFile(new Blob([resultTablesToCsv(voteEffectResultTables(vm.result, vm.preferences[vm.result.request.key] ?? {}))],
      { type: 'text/csv;charset=utf-8' }), 'effetto-del-voto.csv'); }
    catch (e) { controller.error = { operation: 'export', diagnostic: errorDiagnostic(e, 'VOTE_EFFECT_EXPORT_FAILED') }; revision++; }
  }
  const planReason = { 'no-generable-inputs': 'Nessun input generabile nelle simulazioni richieste.', 'no-capacity': 'Non ci sono margini per aggiungere neppure un voto rispettando tutti i limiti.',
    'manual-increment-exceeds-limit': 'L’incremento manuale supera il limite comune. Riducilo e avvia una nuova analisi.' };
</script>

<svelte:head><title>Effetto del voto · Elezioni politiche</title><meta name="description" content="Confronta l’effetto di voti aggiunti a una lista, sui suoi eletti e su quelli delle altre liste." /></svelte:head>
<div class="vote-effect-page">
  <header>
    <a href={resolve('/politics')}>← Scenario e simulazione delle politiche</a>
    <p class="eyebrow">Analisi delle elezioni politiche</p>
    <h1>Effetto del voto</h1>
    <p>Stima come voti aggiunti a una lista cambiano i suoi eletti e quelli degli altri destinatari. Puoi partire da uno scenario, senza simulazioni già eseguite.</p>
  </header>

  {#if vm}
    <section class="panel" aria-labelledby="vote-effect-source">
      <h2 id="vote-effect-source">Scenario da analizzare</h2>
      <fieldset disabled={vm.busy || !vm.ready}>
        <legend class="visually-hidden">Caricamento dello scenario</legend>
        <div class="actions"><button type="button" onclick={() => controller.useCurrentDraft()}>Usa lo scenario corrente</button>
          <label>Importa scenario politico<input type="file" accept=".json,.gz" onchange={e => { const f = e.currentTarget.files?.[0]; if (f) void controller.importFile(f); e.currentTarget.value = ''; }} /></label>
        </div>
      </fieldset>
      {#if vm.fields.source}<p class="field-error" role="alert">{vm.fields.source}</p>{/if}
      {#if error && vm.error?.operation === 'source'}<Notice severity="error"><strong>{error.label}</strong><p>{error.detail}</p></Notice>{/if}
      {#if vm.scenario}
        <h3>{vm.scenario.name}</h3><p>{vm.sourceLabel}</p>
        <dl class="scenario-meta"><div><dt>Legge e modello</dt><dd>{vm.scenario.selection.scrutiny.id === 'politiche-reform-2026-v1' ? 'Riforma 2026' : 'Rosatellum'} · {activeGenerator(vm.scenario).id}</dd></div>
          <div><dt>Data elezione</dt><dd>{vm.scenario.electionDate}</dd></div>
          <div><dt>Seed della generazione</dt><dd><code>{vm.scenario.execution.simulationSeed}</code></dd></div>
          <div><dt>Seed del fitting</dt><dd><code>{vm.scenario.execution.fittingSeed}</code></dd></div>
        </dl>
      {:else}<p>Importa un file oppure usa lo scenario salvato nell’editor. Il caricamento verifica i dati; puoi poi preparare una stima centrale di h oppure avviare l’analisi.</p>{/if}
    </section>

    <section class="panel" aria-labelledby="vote-effect-config">
      <h2 id="vote-effect-config">Configura l’intervento</h2>
      <form novalidate onsubmit={e => { e.preventDefault(); void controller.run(); }}>
        <fieldset disabled={vm.busy || !vm.ready}>
          <legend class="visually-hidden">Configurazione della prossima analisi</legend>
          <div class="form-grid">
            <div class="field"><label for="ve-n">Numero di simulazioni dell’analisi</label><input id="ve-n" type="number" min="1" max={MAX_POLITICS_SIMULATIONS} step="1" value={vm.form.simulations}
              aria-invalid={!!vm.fields.simulations} aria-describedby={vm.fields.simulations ? 've-n-error ve-n-help' : 've-n-help'}
              oninput={e => controller.changeForm({ simulations: e.currentTarget.valueAsNumber })} />
              {#if vm.fields.simulations}<span class="field-error" id="ve-n-error">{vm.fields.simulations}</span>{/if}
            </div>
            <div class="field"><label for="ve-mode">Rami dell’intervento</label><select id="ve-mode" value={vm.form.mode} disabled={!vm.scenario || vm.scenario.renewal !== 'joint'} onchange={e => controller.changeForm({ mode: e.currentTarget.value as 'joint' | 'camera' | 'senato' })}>
              {#if !vm.scenario || vm.scenario.renewal === 'joint'}<option value="joint">Entrambe · Camera e Senato</option>{/if}
              {#if !vm.scenario || vm.scenario.renewal !== 'senato'}<option value="camera">Camera</option>{/if}
              {#if !vm.scenario || vm.scenario.renewal !== 'camera'}<option value="senato">Senato</option>{/if}
            </select></div>
            {#each ['camera', 'senato'] as ch (ch)}
              {#if vm.form.mode === 'joint' || vm.form.mode === ch}
                {@const chamber = ch as 'camera' | 'senato'}
                {@const choices = !vm.catalogue ? [] : ch === 'camera' ? vm.catalogue.destinations.filter(d => d.location.chamber === 'camera') : voteEffectSenateChoices(vm.catalogue, vm.form)}
                <div class="field"><label for={`ve-destination-${ch}`}>Collegio {chamberName(chamber)}</label><select id={`ve-destination-${ch}`} value={vm.form[chamber]} aria-invalid={!!vm.fields[chamber]} aria-describedby={vm.fields[chamber] ? `ve-${ch}-error` : undefined}
                    disabled={!vm.catalogue} onchange={e => controller.chooseDestination(chamber, e.currentTarget.value)}>
                  <option value="">Scegli il collegio</option>{#each choices as d (locationKey(d.location))}<option value={locationKey(d.location)}>{d.name} · {d.location.code}</option>{/each}
                </select>{#if vm.fields[chamber]}<span class="field-error" id={`ve-${ch}-error`}>{vm.fields[chamber]}</span>{/if}</div>
              {/if}
            {/each}
            <div class="field"><label for="ve-increment">Scelta dell’incremento</label><select id="ve-increment" value={vm.form.increment} onchange={e => controller.changeForm({ increment: e.currentTarget.value as 'automatic' | 'manual' })}>
              <option value="automatic">Automatico · K = 10</option><option value="manual">Manuale</option>
            </select></div>
            {#if vm.form.increment === 'manual'}<div class="field"><label for="ve-h">Incremento manuale h</label><select id="ve-h" value={vm.form.votes} aria-invalid={!!vm.fields.increment} aria-describedby={vm.fields.increment ? 've-h-error' : undefined} onchange={e => controller.changeForm({ votes: Number(e.currentTarget.value) })}>
              {#each incrementPowers as n (n)}<option value={n}>{n.toLocaleString('it-IT')}</option>{/each}
            </select>{#if vm.fields.increment}<span id="ve-h-error" class="field-error">{vm.fields.increment}</span>{/if}</div>{/if}
          </div>
          <p id="ve-n-help">1.000 è il valore iniziale, non un minimo. Più simulazioni aumentano il lavoro e possono cambiare l’incremento automatico; cambiare N richiede una nuova analisi.</p>
          {#if vm.form.mode === 'joint'}<p>Si aggiungono h voti alla stessa lista <strong>in ciascuna Camera</strong>. Il secondo collegio viene precompilato soltanto quando la corrispondenza geografica è univoca; altrimenti scegli fra quelli pertinenti.</p>{/if}
          <details><summary>Come viene scelto h e quali voti vengono aggiunti</summary>
            <p>La pianificazione usa tutte le simulazioni richieste e K = 10. Arrotonda la scala alla potenza di dieci superiore e applica un limite comune: massimo 1% dei voti validi e rispetto dell’elettorato disponibile. h è lo stesso per tutte le liste e tutte le simulazioni.</p>
            <p>Gli elettori senza un voto valido ora votano la lista senza nuove preferenze. L’elettorato e i voti alle altre liste rimangono invariati. K non garantisce un numero di cambiamenti e non è una soglia per mostrare i risultati.</p>
          </details>
          {#if availability.length}<details><summary>Liste confrontabili nei collegi selezionati</summary><ul>
            {#each availability as a (a.id)}<li><strong>{a.name}</strong> · {a.reason || 'Disponibile'}</li>{/each}
          </ul></details>{/if}
          <p>La stima preliminare prepara il modello, con fitting per M02 se necessario, senza simulazioni o scrutini. La preparazione viene riutilizzata all’avvio con lo stesso scenario e N.</p>
          <button type="button" disabled={!vm.catalogue} onclick={() => controller.estimateIncrement()}>Stima h senza simulazioni</button>
          {#if vm.incrementPreview}
            <p role="status" aria-live="polite">Stima centrale preliminare:
              {#if vm.incrementPreview.increment > 0}<strong>h ≈ {vm.incrementPreview.increment.toLocaleString('it-IT')}</strong> per ramo.
              {:else}<strong>Nessun incremento ammissibile nella proiezione centrale.</strong>{/if}
              Scala automatica prima dei limiti stimati: {vm.incrementPreview.automaticIncrement.toLocaleString('it-IT')}.
              È una proiezione centrale di riferimento, non l’attesa matematica dei voti. La pianificazione su tutti gli ID confermerà h e i limiti comuni; il valore può cambiare.</p>
          {/if}
          <button type="submit" class="primary" disabled={!vm.catalogue}>Avvia analisi</button>
        </fieldset>
      </form>
    </section>

    <section class="panel" aria-labelledby="vote-effect-status">
      <h2 id="vote-effect-status">Avanzamento</h2>
      <p role="status" aria-live="polite" aria-atomic="true">{vm.status}{#if vm.progress} · {vm.progress.completed}/{vm.progress.total}{/if}</p>
      {#if vm.progress}<progress aria-label="Avanzamento della fase corrente" value={vm.progress.completed} max={vm.progress.total}></progress>
        <p>Tempo osservato nella richiesta: {Math.round(vm.progress.elapsedMs / 1000)} s.</p>{/if}
      {#if vm.busy}<button disabled={vm.cancelling} onclick={() => controller.cancel()}>{vm.cancelling ? 'Annullamento in corso' : 'Annulla calcolo'}</button>{/if}
      {#if vm.note}<Notice severity="info" as="p">{vm.note}</Notice>{/if}
      {#if error && vm.error?.operation !== 'source'}<Notice severity="error"><strong>{error.label}</strong><p>{error.detail}</p></Notice>{/if}
      {#if storageError}<Notice severity="warning"><strong>{storageError.label}</strong><p>{storageError.detail}</p></Notice>{/if}
      {#if error || storageError}<details><summary>Dettagli dell’errore</summary>
        {#each [...(error?.diagnostics ?? []), ...(storageError?.diagnostics ?? [])] as d, i (i)}<p><code>{d.code}</code> {d.message}</p>{/each}
      </details>{/if}
      {#if vm.persistence === 'temporary'}<Notice severity="warning"><p>Modalità temporanea: i nuovi dati si perdono chiudendo la pagina. La precedente copia salvata resta disponibile.</p>
        <button disabled={vm.busy} onclick={() => controller.switchStorage(false)}>Torna alla copia salvata</button></Notice>
      {:else if vm.error?.diagnostic.code === 'VOTE_EFFECT_STORAGE_QUOTA' || vm.error?.diagnostic.code === 'VOTE_EFFECT_STORAGE_FAILED' || vm.storageError?.operation === 'restore'}<button disabled={vm.busy} onclick={() => controller.switchStorage(true)}>Usa memoria temporanea</button>{/if}
    </section>

    <section class="panel" aria-labelledby="vote-effect-saved">
      <h2 id="vote-effect-saved">Analisi salvate in questo browser</h2>
      {#if vm.sessions.length || vm.selected}<label for="ve-saved">Analisi salvata</label><select id="ve-saved" value={vm.selected} disabled={vm.busy} onchange={e => { if (e.currentTarget.value) void controller.load(e.currentTarget.value); }}>
        <option value="">Seleziona un’analisi</option>
        {#if vm.selected && !vm.sessions.some(s => s.id === vm.selected)}<option value={vm.selected}>Analisi richiesta · {vm.selected}</option>{/if}
        {#each vm.sessions as s (s.id)}<option value={s.id}>{s.name} · {voteEffectPhaseLabel(s.phase)} · {s.processed}/{s.requested} · {new Date(s.updatedAt).toLocaleString('it-IT')}</option>{/each}
      </select>{:else}<p>Nessuna analisi salvata. Puoi iniziare direttamente dallo scenario.</p>{/if}
      <button disabled={vm.busy} onclick={() => controller.newAnalysis()}>Nuova analisi da scenario</button>
    </section>

    {#if vm.result}
      {@const result = vm.result}
      <section class="panel results" aria-labelledby="vote-effect-result">
        <h2 id="vote-effect-result">Risultati · {result.request.snapshot.scenario.name}</h2>
        <p>{result.layout.law === 'politiche-reform-2026-v1' ? 'Riforma 2026' : 'Rosatellum'} · {activeGenerator(result.request.snapshot.scenario).id} · intervento {result.request.selection.mode === 'joint' ? 'Camera e Senato' : chamberName(result.request.selection.mode)}.</p>
        <p>{voteEffectPhaseLabel(result.phase)} · {result.statistics?.processed ?? 0}/{result.layout.requested} simulazioni confrontate.
          Pianificazione: {result.planning.available}/{result.layout.requested} input disponibili.</p>
        {#if result.plan?.status === 'ready'}<Notice severity="info"><p><strong>h = {formatVoteEffectNumber(result.plan.increment)} voti per ramo selezionato</strong> · stesso incremento per tutte le liste.</p>
          <p>Scala automatica: {formatVoteEffectNumber(result.plan.automaticIncrement)}; limite comune: {formatVoteEffectNumber(result.plan.maximum)}.</p>
          {#if result.plan.reduced}<p>La scala automatica è stata ridotta per rispettare i limiti.</p>{/if}
        </Notice>{:else if result.plan?.status === 'blocked'}<Notice severity="warning" as="p">{planReason[result.plan.reason]}</Notice>{/if}
        <div class="actions">
          {#if result.phase === 'planning' || result.phase === 'analysis'}<button disabled={vm.busy} onclick={() => controller.resume()}>Riprendi analisi</button>{/if}
          <button disabled={vm.busy} onclick={() => controller.useScenario(result.request.snapshot.scenario, `Scenario dell’analisi: ${result.request.snapshot.scenario.name}`)}>Usa questo scenario per una nuova analisi</button>
          <button disabled={vm.busy || !result.statistics} onclick={exportCsv}>Scarica analisi CSV</button>
          <button disabled={vm.busy} onclick={() => controller.deleteViewed()}>Elimina questa analisi</button>
        </div>
        {#if result.statistics}
          <VoteEffectResults {result} />
          <VoteEffectUtility {result} weights={vm.preferences[result.request.key] ?? {}} onchange={(id, value) => controller.setPreference(id, value)} />
        {/if}
        <details>
          <summary>Configurazione e provenienza dell’analisi salvata</summary>
          <p>La configurazione del risultato è congelata: le modifiche ai controlli sopra valgono per la prossima analisi.</p>
          <p>Seed generazione: <code>{result.request.snapshot.scenario.execution.simulationSeed}</code> · Seed fitting: <code>{result.request.snapshot.scenario.execution.fittingSeed}</code>.</p>
          <ul>{#each result.request.selection.destinations as d (locationKey(d.location))}<li>{chamberName(d.location.chamber)} · {d.name} · {d.location.code}</li>{/each}</ul>
          <p>Scenario <code>{result.request.snapshot.scenarioSha256}</code></p><p>Implementazione <code>{result.binding.implementationId}</code></p>
          {#if result.plan && 'limits' in result.plan}<ul>{#each result.plan.limits as l (l.kind)}<li>{l.kind === 'valid-vote-share' ? 'Limite dell’1% dei voti validi' : 'Elettori disponibili'}: {formatVoteEffectNumber(l.maximum)} · {chamberName(l.chamber)} · ID {l.simulation}.</li>{/each}</ul>{/if}
        </details>
        <details>
          <summary>Diagnostica delle simulazioni</summary>
          <p>Consulta gli ID originali, gli errori e gli avvisi. Gli esiti mancanti rimangono nel denominatore dell’analisi.</p>
          <div class="actions"><button disabled={vm.busy || vm.evidenceLoading} onclick={() => controller.loadEvidence('planning')}>Dettagli pianificazione</button>
            <button disabled={vm.busy || vm.evidenceLoading} onclick={() => controller.loadEvidence('analysis')}>Dettagli dei confronti</button></div>
          {#if vm.evidence}
            <p>{vm.evidencePhase === 'planning' ? 'Pianificazione' : 'Confronti'} · {vm.evidence.committedThrough} ID salvati.</p>
            {#each vm.evidence.rows as row (row.simulation)}<details class="evidence-row"><summary>ID {row.simulation} · {row.unavailable ? 'Input indisponibile' : `${row.diagnostics.length} gruppi di segnalazioni`}</summary>
              {#each row.diagnostics as d, i (i)}<div><strong>{d.stage === 'alternative' ? `Voti aggiunti alla lista ${d.listId}` : d.stage === 'base' ? 'Scrutinio originale' : 'Generazione e pianificazione'}</strong>
                {#if d.error}<p class="field-error"><code>{d.error.code}</code> {d.error.message}</p>{/if}
                {#each d.warnings ?? [] as w, j (j)}<p>{w.severity === 'error' ? 'Errore' : 'Avviso'} · <code>{w.code}</code> {w.message}</p>{/each}
              </div>{/each}
            </details>{/each}
            {#if vm.evidence.nextAfter !== null}<button disabled={vm.evidenceLoading} onclick={() => controller.loadEvidence(vm.evidencePhase, vm.evidence!.nextAfter!)}>ID successivi</button>{/if}
          {/if}
        </details>
      </section>
    {/if}
  {/if}
</div>
<style>
  .vote-effect-page { display: grid; gap: var(--space-4); min-width: 0; }
  header { max-width: 56rem; }
  h1 { font-size: clamp(2rem, 5vw, 3rem); margin-block: var(--space-2); }
  .eyebrow { color: var(--color-text-muted); margin-block-end: 0; }
  .panel { padding: clamp(0.75rem, 2vw, 1.5rem); background: var(--color-surface); border: 1px solid var(--color-border); border-radius: var(--radius-panel); min-width: 0; }
  .panel h2 { margin-block-start: 0; }
  fieldset { border: 0; padding: 0; margin: 0; min-width: 0; }
  .form-grid, .scenario-meta { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 18rem), 1fr)); gap: var(--space-4); }
  .scenario-meta { margin-block: var(--space-4); }
  dt { color: var(--color-text-muted); font-size: var(--text-small); }
  dd { margin: 0; overflow-wrap: anywhere; }
  label { display: grid; gap: var(--space-1); }
  .field { display: grid; align-content: start; gap: var(--space-1); }
  input, select { max-width: 100%; min-width: 0; }
  .actions { display: flex; flex-wrap: wrap; gap: var(--space-3); align-items: center; margin-block: var(--space-4); }
  .primary { margin-block-start: var(--space-4); background: var(--color-accent); color: var(--color-on-accent); }
  .primary:hover { background: var(--color-accent-hover); }
  .field-error { color: var(--color-error-text); }
  progress { width: min(100%, 36rem); }
  details { margin-block: var(--space-3); }
  summary { font-weight: 600; }
  code { overflow-wrap: anywhere; }
  .results { display: grid; gap: var(--space-4); }
  .evidence-row { border-bottom: 1px solid var(--color-border); padding-block: var(--space-2); }
</style>
