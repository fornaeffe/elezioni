<script lang="ts">
  import Notice from '$lib/ui/Notice.svelte';
  import { onMount, tick } from 'svelte';
  import { useAppStatus, type StatusEntry, type StatusError } from '$lib/app-status.svelte';
  import { errorDiagnostic } from '$lib/core/operation-error';
  import { downloadResultFile as download } from '$lib/core/result-export';
  import { queueVoteEffectScenario } from './vote-effect/handoff';
  import { resolve } from '$app/paths';
  import CommonPoliticsEditor from './editor/CommonPoliticsEditor.svelte';
  import PoliticsSessionResults from './PoliticsSessionResults.svelte';
  import { createDefaultCommonPoliticsScenario } from './scenario/defaults';
  import { PoliticsWorkspaceController, type PoliticsFailure, type PoliticsOperation } from './workspace-controller';
  import { PoliticsClient } from './execution/client';
  import { loadEditorAssets } from './editor/assets';
  import { parsePoliticsScenario } from './scenario/validation';
  import { parsePoliticsCheckpoint } from './files/checkpoint';
  import { inspectPoliticsFile } from './files/metadata';
  import { decodeScenario } from './scenario/serialization';
  import { JsonStreamReader, jsonFileStream } from '../core/json-stream';
  import { takeWorkspaceImport } from '../workspaces/handoff';
  import { fileWorkspace } from '../workspaces/import-routing';
  import { navigateWorkspaceImport } from '../workspaces/navigation';
  import { workerMemoryWarning, workerHeapWarning } from '../core/reform-worker-capacity';
  import { OLD_POLITICS_FORMAT } from './files/validation';
  import { archiveProgressText, type ArchiveProgressListener } from '../core/archive-progress';
  let controller: PoliticsWorkspaceController;
  let client = $state<PoliticsClient>()!;
  let render = $state(0), ready = $state(false), editorEpoch = $state(0), exporting = $state(false);
  let progress = $state('');
  let fileError = $state<StatusError | null>(null);
  const failureLabels: Record<PoliticsOperation, string> = {
    'restore-draft': 'Bozza salvata non caricata',
    'restore-index': 'Indice delle sessioni non caricato',
    'save-draft': 'Bozza non salvata',
    'save-index': 'Indice delle sessioni non salvato',
    prepare: 'Impossibile preparare il modello',
    'load-checkpoint': 'Checkpoint non caricato',
    cancel: 'Operazione non annullata',
    run: 'Esecuzione della simulazione non riuscita',
    'select-session': 'Sessione selezionata non disponibile',
    'import-result': 'Risultati non caricati',
    'load-scenario': 'Scenario non caricato',
  };
  function failureStatus({ operation, diagnostic }: PoliticsFailure): StatusError {
    const detail = diagnostic.code === 'REFERENCE_SUBJECT'
      ? 'Controlla che i riferimenti puntino a liste presenti nello scenario o a componenti dichiarati come nuovi.'
      : diagnostic.code === 'POLITICS_MODEL_NOT_PREPARED' ? 'Prepara il modello prima di avviare la simulazione.'
      : diagnostic.code === 'POLITICS_BONUS_CANDIDATURES_INCOMPATIBLE'
        ? 'Impossibile completare i listini del premio rispettando le candidature fissate e i vincoli di composizione. Per ogni candidato manuale al premio indica una candidatura ordinaria valida nella circoscrizione; fissa anche nel listino del premio le persone manuali che lo precedono nella lista ordinaria. Verifica inoltre i vincoli di genere. Consulta i dettagli per il territorio e i candidati interessati.'
        : undefined;
    return { state: 'error', label: failureLabels[operation], detail, diagnostics: [diagnostic] };
  }
  let lawFilter = $state(''), modelFilter = $state('');
  const view = $derived.by(() => { render; return ready ? { scenario: controller.scenario, sessions: controller.sessions, selected: controller.selected,
    viewed: controller.viewed, busy: controller.busy, preparing: controller.preparing, status: controller.status,
    error: controller.error, storageError: controller.storageError, stale: controller.stale, recommendation: controller.recommend1000,
    preparation: controller.preparation } : null; });
  function editorScenario() {
    render;
    return controller.scenario;
  }
  const execution = $derived(view ? { busy: view.busy,
    workerInfo: view.preparation ? { requested: view.scenario.execution.workers.kind === 'auto' ? 'automatici' : String(view.scenario.execution.workers.count),
      recommended: view.preparation.capacity.recommended, maximum: view.preparation.capacity.maximum,
      memoryMiB: Math.ceil(view.preparation.capacity.perWorkerBytes / 1048576),
      warning: view.scenario.execution.workers.kind === 'fixed' && (workerMemoryWarning(view.scenario.execution.workers.count, view.preparation.capacity) || workerHeapWarning(view.scenario.execution.workers.count, view.preparation.capacity)) } : undefined,
    onRun: () => { void controller.run(); }, onFit: () => controller.prepare(true),
    onImportCheckpoint: (file: File) => { void importCheckpoint(file); },
    onExportCheckpoint: view.preparation && !view.preparing ? () => { void exportCheckpoint(); } : undefined } : undefined);
  const statusId = $props.id();
  const executionStatus = $derived<StatusEntry>(!view ? { state: 'working', label: 'Inizializzazione' }
    : view.busy || view.preparing ? { state: 'working', label: view.status, detail: progress, cancel: () => void controller.cancel() }
    : { state: 'ready', label: view.status, detail: progress });
  const failure = $derived(view?.error);
  const storageFailure = $derived(view?.storageError);
  let executionError = $derived(failure ? failureStatus(failure) : null);
  let storageError = $derived(storageFailure ? failureStatus(storageFailure) : null);
  const { startActivity } = useAppStatus(
    { id: `${statusId}-execution`, get current() { return executionStatus; } },
    { id: `${statusId}-execution-error`, get current() { return executionError; },
      dismiss(error) { if (executionError === error) executionError = null; } },
    { id: `${statusId}-storage-error`, get current() { return storageError; },
      dismiss(error) { if (storageError === error) storageError = null; } },
    { id: `${statusId}-file-error`, get current() { return fileError; },
      dismiss(error) { if (fileError === error) fileError = null; } },
  );
  async function track<T>(label: string, task: (progress: ArchiveProgressListener) => Promise<T>): Promise<T> {
    const activity = startActivity(label);
    try {
      await tick(); await new Promise<void>(resolve => setTimeout(resolve, 0));
      return await task(progress => activity.progress(archiveProgressText(progress)));
    } finally { activity.finish(); }
  }
  async function exportCheckpoint() {
    fileError = null;
    try { await track('Preparazione checkpoint per il download', async () => { const checkpoint = await client.checkpoint(); if (!checkpoint) throw new Error('Checkpoint non applicabile a M01'); download(new Blob([JSON.stringify(checkpoint)]), 'politiche-checkpoint.json'); }); }
    catch (e) { fileError = { state: 'error', label: 'Checkpoint non scaricato', diagnostics: [errorDiagnostic(e, 'CHECKPOINT_EXPORT_FAILED')] }; }
  }
  async function importCheckpoint(file: File) {
    fileError = null;
    const reader = new JsonStreamReader(jsonFileStream(file));
    try { const checkpoint = parsePoliticsCheckpoint(await track('Caricamento checkpoint', () => reader.value())); await reader.finish(); controller.prepare(false, checkpoint); }
    catch (e) { fileError = { state: 'error', label: 'Checkpoint non caricato', diagnostics: [errorDiagnostic(e, 'CHECKPOINT_IMPORT_FAILED')] }; }
    finally { await reader.close(); }
  }
  async function exportResult(format: 'json' | 'csv') {
    if (!view?.viewed) return; fileError = null; exporting = true;
    try { const resultId = view.viewed.id; const file = await track('Preparazione risultati per il download', progress => client.results.call<File>('export', { resultId, owner: controller.owner, format }, progress)); download(file, `politiche-risultati.${format === 'json' ? 'json.gz' : 'csv'}`); }
    catch (e) { fileError = { state: 'error', label: 'Risultati non scaricati', diagnostics: [errorDiagnostic(e, 'RESULT_EXPORT_FAILED')] }; }
    finally { exporting = false; }
  }
  async function loadViewedScenario() { if (await controller.loadViewedScenario()) editorEpoch++; }
  async function stageExternalFile(file: File) {
    const target = await fileWorkspace(file);
    if (target.kind === 'regionali-er') return () => {
      void navigateWorkspaceImport({ file }).catch(e => {
        fileError = { state: 'error', label: 'File regionale non caricato', diagnostics: [errorDiagnostic(e, 'REGIONAL_FILE_IMPORT_FAILED')] };
      });
    };
    const metadata = await inspectPoliticsFile(file);
    return metadata.kind === 'politics-scenario' ? null : () => { void controller.importResult(file); };
  }
  onMount(() => {
    let alive = true;
    const validation = new AbortController();
    client = new PoliticsClient(new Worker(new URL('../workers/politics-workspace.worker.ts', import.meta.url), { type: 'module' }), resolve('/').replace(/\/$/, ''));
    controller = new PoliticsWorkspaceController(createDefaultCommonPoliticsScenario(), { runtime: client, storage: localStorage,
      changed: () => { render++; }, progressChanged: detail => { progress = detail; },
      manifest: (id, owner) => client.results.call('manifest', { resultId: id, owner }),
      importResult: (file, id, owner) => track('Caricamento risultati', progress => client.results.call('import', { file, resultId: id, owner, commonPolitics: true }, progress)),
      validateScenario: async s => { const assets = await loadEditorAssets(s, validation.signal); parsePoliticsScenario(s, assets.context); } });
    client.onPreparationProgress = (detail, completed, total) => controller.preparationProgress(detail, completed, total);
    void controller.initialize().then(async () => {
      if (!alive) return; ready = true;
      const input = takeWorkspaceImport('politics-legacy') ?? takeWorkspaceImport('politics-reform');
      if (!input) return;
      await track('Caricamento file', async () => {
      if (input.payload) throw new Error(OLD_POLITICS_FORMAT);
      const draftAtImport = controller.scenario;
      if (input.file) {
        const metadata = await inspectPoliticsFile(input.file);
        if (metadata.kind !== 'politics-scenario') { await controller.importResult(input.file); return; }
        const scenario = decodeScenario(new Uint8Array(await input.file.arrayBuffer()));
        const assets = await loadEditorAssets(scenario, validation.signal); parsePoliticsScenario(scenario, assets.context);
        if (alive && controller.scenario === draftAtImport && !controller.busy) { controller.change(scenario); editorEpoch++; }
      } else if (input.scenario) {
        const scenario = parsePoliticsScenario(input.scenario), assets = await loadEditorAssets(scenario, validation.signal);
        parsePoliticsScenario(scenario, assets.context);
        if (alive && controller.scenario === draftAtImport && !controller.busy) { controller.change(scenario); editorEpoch++; }
      }
      });
    }).catch(e => {
      if (alive) fileError = { state: 'error', label: 'File non caricato', diagnostics: [errorDiagnostic(e, 'WORKSPACE_FILE_IMPORT_FAILED')] };
    });
    return () => { alive = false; validation.abort(); controller.dispose(); };
  });
</script>
<svelte:head><title>Elezioni politiche</title></svelte:head>
{#if ready}
  <nav class="analysis-entry" aria-label="Analisi dello scenario">
    <a href={resolve('/politics/vote-effect')} onclick={() => queueVoteEffectScenario(controller.scenario, 'Copia dello scenario corrente')}>Analizza l’effetto del voto su questo scenario</a>
  </nav>
  {#key editorEpoch}<CommonPoliticsEditor scenario={editorScenario()} onchange={s => { controller.change(s); }} {execution} {stageExternalFile} />{/key}
{/if}
{#if view}
  <section class="sessions" aria-label="Sessioni dei risultati">
    <h2>Risultati delle elezioni politiche</h2>
    {#if view.viewed?.politics}
      {@const record = view.viewed}
      <p>Scenario eseguito: {record.politics!.run.executedScenario.name} · {record.politics!.run.execution.generator.id}@{record.politics!.run.execution.generator.version} · {record.result.completedSimulations}/{record.result.benchmark.simulations} simulazioni salvate · worker effettivi {record.politics!.run.execution.actualWorkers}.</p>
      <a href={resolve('/politics/vote-effect')} onclick={() => queueVoteEffectScenario(record.politics!.run.executedScenario, `Scenario eseguito: ${record.politics!.run.executedScenario.name}`)}>Analizza l’effetto del voto dallo scenario eseguito</a>
      {#if view.stale}<Notice as="p" severity="warning" role="status">Lo scenario è stato modificato: questi
        risultati si riferiscono ad uno scenario precedente, che è conservato 
        insieme ai risultati ed è possibile ripristinare. Per ottenere i risultati
        relativi allo scenario modificato occorre avviare una nuova simulazione.</Notice>{/if}
      {#if view.recommendation}<Notice as="p" severity="info" role="status">Le 10 simulazioni sono riuscite. Per risultati significativi consigliamo 1.000 simulazioni: modifica il numero e avvia una nuova esecuzione.</Notice>{/if}
    {/if}
    <details class="result-transfer">
      <summary>Caricamento, selezione e download dei risultati</summary>
      <label>Importa risultati<input type="file" accept=".json,.gz" onchange={e => { const file = e.currentTarget.files?.[0]; if (file) void controller.importResult(file); e.currentTarget.value = ''; }} /></label>
      <div class="controls"><label>Filtro legge<select bind:value={lawFilter}><option value="">Tutte</option><option value="politiche-r-parity-v1">Rosatellum</option><option value="politiche-reform-2026-v1">Riforma 2026</option></select></label>
        <label>Filtro modello<select bind:value={modelFilter}><option value="">Tutti</option><option value="M01">M01</option><option value="M02">M02</option></select></label></div>
      <label>Sessione dei risultati<select value={view.selected} onchange={e => { void controller.selectSession(e.currentTarget.value); }}>
        <option value="" disabled>Seleziona una sessione</option>
        {#each view.sessions.filter(s => s.id === view.selected || (!lawFilter || s.law === lawFilter) && (!modelFilter || s.model.startsWith(modelFilter))) as s (s.id)}
          <option value={s.id}>{s.law === 'politiche-r-parity-v1' ? 'Rosatellum' : 'Riforma 2026'} · {s.model} · {s.createdAt} · {s.renewal} · {s.completed}/{s.requested}</option>
        {/each}
      </select></label>
      {#if view.viewed?.politics}
        <div class="controls"><button disabled={view.busy} onclick={loadViewedScenario}>Carica lo scenario di questa sessione</button>
          <button disabled={exporting || view.busy} onclick={() => exportResult('json')}>Scarica archivio risultati JSON.gz</button>
          <button disabled={exporting || view.busy} onclick={() => exportResult('csv')}>Scarica risultati CSV</button></div>
      {/if}
    </details>
    {#if view.viewed?.politics}
      {@const record = view.viewed}
      {#key `${record.id}:${record.result.completedSimulations}:${record.result.storage?.state}`}<PoliticsSessionResults {record} client={client.results} />{/key}
    {/if}
  </section>
{/if}
<style>
  .analysis-entry { margin-block-end: var(--space-4); }
  .sessions { margin-block-start: var(--space-4); padding-block-start: var(--space-4); border-top: 1px solid var(--color-border); }
  .result-transfer { margin-block: var(--space-3) var(--space-4); }
  .result-transfer > summary { font-weight: 600; }
  label { display: grid; gap: var(--space-1); margin-block: var(--space-3); }
  .controls { display: flex; flex-wrap: wrap; gap: var(--space-3); }
</style>
