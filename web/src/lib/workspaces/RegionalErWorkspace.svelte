<script lang="ts">
  import { useAppStatus, type StatusEntry, type StatusError } from '$lib/app-status.svelte';
  import WorkspaceMessages from './WorkspaceMessages.svelte';
  import Notice from '$lib/ui/Notice.svelte';
  import { navigateWorkspaceImport } from './navigation';
  import { takeWorkspaceImport } from './handoff';
  import WorkspaceShell from './WorkspaceShell.svelte';
  import RunControls from './RunControls.svelte';
  import ResultTableView from './ResultTable.svelte';
  import { createWorkspaceExecution } from './controller.svelte';
  import { snapshotDescriptors } from './snapshots.generated';
  import { fileWorkspace, regionalScenarioWorkspace as scenarioWorkspace } from './import-routing';
  import { isOtherList, setOtherListEnabled, OTHER_LIST_COLOR } from '$lib/core/other-list';
  import { errorDiagnostic, type ErrorDiagnostic } from '$lib/core/operation-error';
  import { resolve } from '$app/paths';
  import { Download, Play, Plus, RotateCcw, Trash2, Upload } from '@lucide/svelte';
  import { onMount, tick } from 'svelte';
  import SimulationWorker from '$lib/workers/simulation.worker?worker';
  import RegionalErResultCharts from '$lib/regional-er/RegionalErResultCharts.svelte';
  import type { ResultTable } from '$lib/core/result-table';
  import type {
    Scenario,
    ScenarioListCorrespondence,
    ScenarioLocalShareOverride,
    ScenarioLocalShareOverrideScope,
  } from '$lib/core/scenario-types';
  import type { ScrutinyWarning } from '$lib/core/diagnostics';
  import type { SimulationRequest } from '$lib/core/simulation-protocol';
  import type { SimulationResult } from '$lib/core/simulation-result';
  import {
    createSimulationResultExport,
    parseSimulationResultExport,
    resultTablesToCsv,
    type SimulationResultExport
  } from '$lib/core/result-export';
  import { buildRegionalErResultCharts } from '$lib/regional-er/result-charts';
  import { regionalErResultPlotTableNames } from '$lib/regional-er/result-presentation';
  import {
    buildRegionalErScenarioLocalShareOverrideGroups,
    cloneRegionalErScenario,
    createDefaultRegionalErScenario,
    createRegionalErScenarioCoalition,
    createRegionalErScenarioList,
    parseRegionalErScenario,
    regionalErAbstentionListName,
    regionalErScenarioStorageKey,
    removeRegionalErScenarioCoalition,
    removeRegionalErScenarioList,
    removeRegionalErScenarioLocalShareOverride,
    renameRegionalErScenarioCoalition,
    renameRegionalErScenarioList,
    serializeRegionalErScenario,
    updateRegionalErScenarioHistoricalCorrespondence,
    updateRegionalErScenarioLocalShareOverride,
    upsertRegionalErScenarioLocalShareOverride,
    validateRegionalErScenario
  } from '$lib/scenario/regional-er';
  import { generatedPoliticsMunicipalities } from '$lib/scenario/politics-municipalities.generated';

  type UiMessageSeverity = 'info' | 'warning' | 'error';

  interface UiMessage {
    code: string;
    message: string;
    severity: UiMessageSeverity;
    diagnostic?: ErrorDiagnostic;
  }

  const statusErrorLabels = new Map([
    ['WORKER_ERROR', 'Simulazione regionale non riuscita'],
    ['SCENARIO_LOAD_ERROR', 'Scenario regionale non caricato'],
    ['RESULT_LOAD_ERROR', 'Risultati regionali non caricati'],
    ['DOWNLOAD_ERROR', 'Risultati regionali non scaricati'],
  ]);

  interface LocationOption {
    scope: ScenarioLocalShareOverrideScope;
    code: string;
    label: string;
    sublabel: string;
    searchText: string;
  }

  const dataVersion = snapshotDescriptors['regional-er']!.version;
  const diagnosticTableNames = new Set(['Generated regional runs']);
  const internalTableNames = new Set<string>(regionalErResultPlotTableNames);
  const regionalMunicipalities = generatedPoliticsMunicipalities.filter((row) => row.REGIONE === 'Emilia-Romagna');

  let simulations = $state(10);
  let seed = $state('regionali-er-2027');
  const execution = createWorkspaceExecution(() => new SimulationWorker());
  const running = $derived(execution.running);
  let busyAction = $state('');
  let tables = $state<ResultTable[]>([]);
  let messages = $state<UiMessage[]>([]);
  let lastResult = $state<SimulationResult | null>(null);
  let resultScenario = $state<Scenario | null>(null);
  let resultScenarioFingerprint = $state('');
  let showDiagnostics = $state(false);
  let showAdvancedScenario = $state(false);
  let scenarioDraft = $state<Scenario>(createDefaultRegionalErScenario());
  let draftStorageReady = false;
  let compressionSupported = $state(false);
  let selectedLocalOverrideScope = $state<ScenarioLocalShareOverrideScope>('municipality');
  let localOverrideSearch = $state('');
  let selectedLocalOverrideLocationCode = $state('');
  let selectedLocalOverrideList = $state('');
  let localOverrideShare = $state(0);
  let fileInput: HTMLInputElement | undefined;
  let resultFileInput: HTMLInputElement | undefined;

  const scenario = $derived(cloneRegionalErScenario(scenarioDraft));
  const validationMessages = $derived(validateRegionalErScenario(scenario));
  const isBusy = $derived(running || busyAction !== '');
  const canRun = $derived(!isBusy && validationMessages.length === 0);
  const elapsedLabel = $derived(`${(lastResult?.benchmark.elapsedMs ?? execution.elapsedMs).toFixed(0)} ms`);
  const scenarioFingerprint = $derived(serializeRegionalErScenario(scenario));
  const resultScenarioChanged = $derived(
    lastResult !== null && resultScenario !== null && scenarioFingerprint !== resultScenarioFingerprint
  );
  const chartScenario = $derived(resultScenario ?? scenario);
  const primaryTables = $derived(
    tables
      .filter((table) => !diagnosticTableNames.has(table.name) && !internalTableNames.has(table.name))
      .sort((left, right) => resultTablePriority(left.name) - resultTablePriority(right.name))
  );
  const diagnosticTables = $derived(tables.filter((table) => diagnosticTableNames.has(table.name)));
  const resultCharts = $derived(buildRegionalErResultCharts(tables, chartScenario));
  const localOverrideGroups = $derived(buildRegionalErScenarioLocalShareOverrideGroups(scenarioDraft));
  const localOverrideLocationOptions = $derived(
    buildLocationOptions().filter((option) => option.scope === selectedLocalOverrideScope)
  );
  const localOverrideSearchResults = $derived(searchLocations(localOverrideSearch, localOverrideLocationOptions));
  const selectedLocalOverrideListName = $derived(selectedLocalOverrideList || scenarioDraft.lists[0]?.name || '');

  const statusId = $props.id();
  const operation = $derived<StatusEntry>(running
    ? { state: 'working', label: 'Simulazione regionale', detail: execution.phase, cancel: execution.cancel }
    : busyAction ? { state: 'working', label: busyAction }
    : { state: 'ready', label: execution.phase === 'cancelled' ? 'Calcolo annullato' : 'Pronto' });
  let operationError = $derived.by((): StatusError | null => {
    const errors = messages.filter(message => statusErrorLabels.has(message.code));
    if (!errors.length) return null;
    return { state: 'error', label: statusErrorLabels.get(errors[0].code) ?? 'Operazione regionale non riuscita',
      diagnostics: errors.map(error => error.diagnostic ?? error) };
  });
  useAppStatus(
    { id: `${statusId}-operation`, get current() { return operation; } },
    { id: `${statusId}-error`, get current() { return operationError; },
      dismiss(error) { if (operationError === error) operationError = null; } },
  );

  onMount(() => {
    try {
      const saved = localStorage.getItem(regionalErScenarioStorageKey);
      if (saved) scenarioDraft = parseRegionalErScenario(saved);
    } catch (error) {
      reportDraftStorageError(error);
    }
    draftStorageReady = true;

    compressionSupported = 'CompressionStream' in globalThis && 'DecompressionStream' in globalThis;
    const incoming = takeWorkspaceImport('regional-er');
    if (incoming?.payload) {
      applyResultExport(incoming.payload);
    } else {
      commitScenarioDraft();
      if (incoming?.file) void importScenarioFile(incoming.file);
    }
    return () => { draftStorageReady = false; };
  });

  function reportDraftStorageError(error: unknown): void {
    messages = [uiMessage('SCENARIO_STORAGE_ERROR', error instanceof Error ? error.message : String(error))];
  }

  function commitScenarioDraft(next = scenarioDraft): void {
    scenarioDraft = next;
    // Bindings can run during hydration, and an import can finish after unmount.
    if (!draftStorageReady) return;
    const text = serializeRegionalErScenario(scenarioDraft);
    try {
      localStorage.setItem(regionalErScenarioStorageKey, text);
    } catch (error) {
      reportDraftStorageError(error);
    }
  }

  function updateDraftFields<T extends object>(target: T, fields: Partial<T>): void {
    Object.assign(target, fields);
    commitScenarioDraft();
  }

  function addList(): void {
    const list = createRegionalErScenarioList(scenarioDraft.coalitions, scenarioDraft.lists);
    updateDraftFields(scenarioDraft, { lists: [...scenarioDraft.lists, list] });
  }

  function removeList(id: string): void {
    commitScenarioDraft(removeRegionalErScenarioList(scenarioDraft, id));
  }

  function addCoalition(): void {
    const coalition = createRegionalErScenarioCoalition(scenarioDraft.coalitions);
    updateDraftFields(scenarioDraft, { coalitions: [...scenarioDraft.coalitions, coalition] });
  }

  function updateCoalitionName(id: string, name: string): void {
    commitScenarioDraft(renameRegionalErScenarioCoalition(scenarioDraft, id, name));
  }

  function removeCoalition(id: string): void {
    commitScenarioDraft(removeRegionalErScenarioCoalition(scenarioDraft, id));
  }

  function updateCorrespondence(id: string, patch: Partial<ScenarioListCorrespondence>): void {
    commitScenarioDraft(updateRegionalErScenarioHistoricalCorrespondence(scenarioDraft, id, patch));
  }

  function resetScenario(): void {
    if (isBusy || !window.confirm(
      'Ripristinare lo scenario predefinito? Le modifiche allo scenario corrente saranno perse. I risultati già calcolati saranno conservati.'
    )) return;
    messages = [uiMessage('SCENARIO_RESET', 'Scenario Emilia-Romagna ripristinato.', 'info')];
    commitScenarioDraft(createDefaultRegionalErScenario());
  }

  function catalogCode(value: string | number): string {
    return String(value).trim();
  }

  function openDefaultDetails(node: HTMLDetailsElement, initiallyOpen: boolean): void {
    if (initiallyOpen) node.open = true;
  }

  function normalizeSearchText(value: string): string {
    return value
      .trim()
      .toLocaleLowerCase('it-IT')
      .normalize('NFKD')
      .replace(/[\u0300-\u036f]/g, '');
  }

  function locationKey(scope: ScenarioLocalShareOverrideScope, code: string): string {
    return `${scope}\u001f${code}`;
  }

  function scopeLabel(scope: ScenarioLocalShareOverrideScope): string {
    if (scope === 'region') return 'Regione';
    if (scope === 'province') return 'Provincia';
    return 'Comune';
  }

  function buildLocationOptions(): LocationOption[] {
    const municipalityOptions = regionalMunicipalities.map((row) => {
      const code = catalogCode(row.CODICE_COMUNE);
      const label = `${row.COMUNE} (${code})`;
      const sublabel = `${row.PROVINCIA} - ${row.REGIONE}`;
      return {
        scope: 'municipality' as const,
        code,
        label,
        sublabel,
        searchText: normalizeSearchText(`${label} ${sublabel}`)
      };
    });
    const provinceGroups = new Map<string, typeof regionalMunicipalities>();
    const regionGroups = new Map<string, typeof regionalMunicipalities>();

    for (const row of regionalMunicipalities) {
      const provinceCode = catalogCode(row.CODICE_PROVINCIA);
      const regionCode = catalogCode(row.CODICE_REGIONE);
      provinceGroups.set(provinceCode, [...(provinceGroups.get(provinceCode) ?? []), row]);
      regionGroups.set(regionCode, [...(regionGroups.get(regionCode) ?? []), row]);
    }

    const provinceOptions = [...provinceGroups.entries()].map(([code, rows]) => {
      const first = rows[0];
      const label = `${first?.PROVINCIA ?? code} (${code})`;
      const sublabel = `${first?.REGIONE ?? ''} - ${rows.length} comuni`;
      return {
        scope: 'province' as const,
        code,
        label,
        sublabel,
        searchText: normalizeSearchText(`${label} ${sublabel}`)
      };
    });
    const regionOptions = [...regionGroups.entries()].map(([code, rows]) => {
      const first = rows[0];
      const label = `${first?.REGIONE ?? code} (${code})`;
      const sublabel = `${rows.length} comuni`;
      return {
        scope: 'region' as const,
        code,
        label,
        sublabel,
        searchText: normalizeSearchText(`${label} ${sublabel}`)
      };
    });

    return [...municipalityOptions, ...provinceOptions, ...regionOptions].sort((left, right) =>
      `${left.scope}\u001f${left.label}`.localeCompare(`${right.scope}\u001f${right.label}`, 'it')
    );
  }

  function searchLocations(query: string, options: LocationOption[]): LocationOption[] {
    const normalized = normalizeSearchText(query);
    if (!normalized) return options.slice(0, 10);
    const tokens = normalized.split(/\s+/).filter(Boolean);
    return options.filter((option) => tokens.every((token) => option.searchText.includes(token))).slice(0, 10);
  }

  function selectLocation(option: LocationOption): void {
    selectedLocalOverrideScope = option.scope;
    selectedLocalOverrideLocationCode = option.code;
    localOverrideSearch = option.label;
  }

  function selectedLocationLabel(scope: ScenarioLocalShareOverrideScope, code: string): string {
    return buildLocationOptions().find((option) => locationKey(option.scope, option.code) === locationKey(scope, code))?.label ?? code;
  }

  function addSelectedLocalOverride(): void {
    if (!selectedLocalOverrideLocationCode || !selectedLocalOverrideListName) return;
    commitScenarioDraft(upsertRegionalErScenarioLocalShareOverride(scenarioDraft, {
      scope: selectedLocalOverrideScope,
      locationCode: selectedLocalOverrideLocationCode,
      list: selectedLocalOverrideListName,
      startingShare: localOverrideShare
    }));
  }

  function updateLocalOverride(id: string, patch: Partial<ScenarioLocalShareOverride>): void {
    commitScenarioDraft(updateRegionalErScenarioLocalShareOverride(scenarioDraft, id, patch));
  }

  function removeLocalOverride(id: string): void {
    commitScenarioDraft(removeRegionalErScenarioLocalShareOverride(scenarioDraft, id));
  }

  function scenarioFilename(): string {
    const slug = scenario.name
      .toLocaleLowerCase('it-IT')
      .replace(/[^a-z0-9]+/g, '-')
      .replace(/^-|-$/g, '');
    return `${slug || 'scenario-regionali-er'}.json`;
  }

  async function withBusy(label: string, action: () => void | Promise<void>): Promise<void> {
    busyAction = label === 'download-scenario' ? 'Preparazione scenario per il download' : label === 'download-results' || label === 'download-csv' ? 'Preparazione risultati per il download' : label;
    try {
      await tick();
      await new Promise<void>(resolve => setTimeout(resolve, 0));
      return await action();
    } catch (error) {
      messages = [uiError('DOWNLOAD_ERROR', error)];
    } finally {
      busyAction = '';
    }
  }

  function downloadBlob(blob: Blob, filename: string): void {
    const url = URL.createObjectURL(blob);
    const link = document.createElement('a');
    link.href = url;
    link.download = filename;
    link.click();
    URL.revokeObjectURL(url);
  }

  function downloadText(content: string, type: string, filename: string): void {
    downloadBlob(new Blob([content], { type }), filename);
  }

  async function downloadScenario(): Promise<void> {
    await withBusy('download-scenario', () =>
      downloadText(serializeRegionalErScenario(scenario), 'application/json', scenarioFilename())
    );
  }

  function resultFilename(extension: 'csv' | 'json.gz'): string {
    const slug = scenario.name
      .toLocaleLowerCase('it-IT')
      .replace(/[^a-z0-9]+/g, '-')
      .replace(/^-|-$/g, '');
    return `${slug || 'risultati-regionali-er'}-${lastResult?.benchmark.simulations ?? simulations}.${extension}`;
  }

  function currentResultExport() {
    if (!lastResult) return null;
    return createSimulationResultExport({
      result: lastResult,
      scenario: resultScenario ?? scenario,
      exportedAt: new Date().toISOString()
    });
  }

  async function gzipText(text: string): Promise<Blob> {
    if (!compressionSupported) return new Blob([text], { type: 'application/json' });
    const stream = new Blob([text], { type: 'application/json' }).stream().pipeThrough(new CompressionStream('gzip'));
    return await new Response(stream).blob();
  }

  function isGzipFile(file: File): boolean {
    return file.name.toLocaleLowerCase().endsWith('.gz') || file.type === 'application/gzip';
  }

  async function readJsonFile(file: File): Promise<string> {
    if (!isGzipFile(file)) return await file.text();
    const stream = file.stream().pipeThrough(new DecompressionStream('gzip'));
    return await new Response(stream).text();
  }

  async function downloadResultsGzip(): Promise<void> {
    if (!lastResult) return;
    await withBusy('download-results', async () => {
      const payload = currentResultExport();
      if (!payload) return;
      const blob = await gzipText(JSON.stringify(payload));
      downloadBlob(blob, resultFilename('json.gz'));
    });
  }

  async function downloadResultsCsv(): Promise<void> {
    const result = lastResult;
    if (!result) return;
    await withBusy('download-csv', () =>
      downloadText(resultTablesToCsv(result.tables), 'text/csv;charset=utf-8', resultFilename('csv'))
    );
  }

  function uiMessage(code: string, message: string, severity: UiMessageSeverity = 'warning'): UiMessage {
    return { code, message, severity };
  }

  function uiError(code: string, error: unknown): UiMessage {
    const diagnostic = errorDiagnostic(error, code);
    return { ...uiMessage(code, diagnostic.message, 'error'), diagnostic };
  }

  function workerMessage(warning: ScrutinyWarning): UiMessage {
    return uiMessage(warning.code, warning.message, warning.severity ?? 'warning');
  }

  function looksLikeResultJson(text: string): boolean {
    try {
      const parsed = JSON.parse(text) as unknown;
      return parsed !== null && typeof parsed === 'object' && 'result' in parsed && 'scenario' in parsed;
    } catch {
      return false;
    }
  }

  function applyResultExport(payload: SimulationResultExport): void {
    if (scenarioWorkspace(payload.scenario).id !== 'regional-er') { void navigateWorkspaceImport({ payload }); return; }
    const importedScenario = parseRegionalErScenario(JSON.stringify({ scenario: payload.scenario }));
    resultScenario = cloneRegionalErScenario(importedScenario);
    resultScenarioFingerprint = serializeRegionalErScenario(importedScenario);
    lastResult = payload.result;
    tables = payload.result.tables;
    messages = [uiMessage('RESULT_IMPORT', `Risultati importati dal JSON esportato il ${payload.exportedAt}.`, 'info')];
    commitScenarioDraft(importedScenario);
  }

  function restoreResultScenario(): void {
    if (!resultScenario) return;
    commitScenarioDraft(cloneRegionalErScenario(resultScenario));
  }

  function chooseScenarioFile(): void {
    fileInput?.click();
  }

  function chooseResultFile(): void {
    resultFileInput?.click();
  }

  async function loadScenarioFile(event: Event): Promise<void> {
    const input = event.currentTarget as HTMLInputElement, file = input.files?.[0];
    if (!file) return;
    try { await importScenarioFile(file); } finally { input.value = ''; }
  }
  async function importScenarioFile(file: File): Promise<void> {
    try {
      busyAction = 'Caricamento file';
      if ((await fileWorkspace(file)).id !== 'regional-er') { await navigateWorkspaceImport({ file }); return; }
      const text = await readJsonFile(file);
      if (looksLikeResultJson(text)) {
        applyResultExport(parseSimulationResultExport(text));
      } else {
        const importedScenario = parseRegionalErScenario(text);
        messages = [uiMessage('SCENARIO_IMPORT', `Scenario importato da ${file.name}.`, 'info')];
        commitScenarioDraft(importedScenario);
      }
    } catch (error) {
      messages = [uiError('SCENARIO_LOAD_ERROR', error)];
    } finally { busyAction = ''; }
  }

  async function loadResultFile(event: Event): Promise<void> {
    const input = event.currentTarget as HTMLInputElement;
    const file = input.files?.[0];
    if (!file) return;

    try {
      busyAction = 'Caricamento risultati';
      if (!isGzipFile(file)) throw new Error('Carica risultati regionali come file .json.gz.');
      if ((await fileWorkspace(file)).id !== 'regional-er') { await navigateWorkspaceImport({ file }); return; }
      applyResultExport(parseSimulationResultExport(await readJsonFile(file)));
    } catch (error) {
      messages = [uiError('RESULT_LOAD_ERROR', error)];
    } finally {
      busyAction = ''; input.value = '';
    }
  }

  function runSimulation(): void {
    if (!canRun) return;
    const scenarioSnapshot = cloneRegionalErScenario(scenarioDraft);
    const request: SimulationRequest = { basePath: resolve('/').replace(/\/$/, ''), kind: 'regionali-er',
      scrutinyAlgorithmId: 'regionali-er-r-parity-v1',
      scenario: scenarioSnapshot, electionDate: scenarioSnapshot.electionDate, simulations, seed, dataVersion };
    tables = []; messages = []; lastResult = null; resultScenario = null; resultScenarioFingerprint = '';
    showDiagnostics = false;
    execution.run(request, message => {
      lastResult = message; tables = message.tables;
      resultScenario = cloneRegionalErScenario(scenarioSnapshot); resultScenarioFingerprint = serializeRegionalErScenario(scenarioSnapshot);
      messages = message.warnings.map(workerMessage);
    }, error => { messages = [uiError('WORKER_ERROR', error)]; });
  }

  function resultTablePriority(name: string): number {
    const order = [
      'Regional election overview',
      'Regional coalition outcomes',
      'Regional average seats by list',
      'Regional vote share by list',
      'Regional province seats by list',
      'Scenario projection'
    ];
    const index = order.indexOf(name);
    return index === -1 ? 100 : index;
  }
</script>

<svelte:head>
  <title>Regionali Emilia-Romagna</title>
</svelte:head>

<WorkspaceShell id="regional-er" busy={isBusy}>
<div class="regional-content">
  <section class="toolbar" aria-label="Simulazione">
    <div>
      <h1>{scenarioDraft.name || 'Regionali Emilia-Romagna'}</h1>
      <p>Workflow regionale Emilia-Romagna senza generazione di candidati individuali.</p>
    </div>
    <RunControls bind:simulations bind:seed {canRun} {running} disabled={!!busyAction} label="Esegui"
      onrun={runSimulation} />
    <span class="elapsed" data-testid="elapsed-ms">{elapsedLabel}</span>
  </section>

  {#if validationMessages.length > 0}
    <Notice as="section" severity="warning" aria-label="Validazione scenario">
      {#each validationMessages as message, i (i)}
        <p>{message}</p>
      {/each}
    </Notice>
  {/if}

  <WorkspaceMessages messages={messages.filter(m => !statusErrorLabels.has(m.code))} result={lastResult} />


  <section class="panel">
    <div class="section-heading">
      <h2>Scenario</h2>
      <div class="button-row">
        <button type="button" onclick={chooseScenarioFile}>
          <Upload size={16} aria-hidden="true" />
          Importa
        </button>
        <button type="button" onclick={downloadScenario}>
          <Download size={16} aria-hidden="true" />
          Scarica
        </button>
        <button type="button" onclick={resetScenario}>
          <RotateCcw size={16} aria-hidden="true" />
          Reset
        </button>
      </div>
      <input
        data-testid="regional-scenario-file-input"
        bind:this={fileInput}
        class="hidden-input"
        type="file"
        accept=".json,.json.gz,application/json,application/gzip"
        onchange={loadScenarioFile}
      />
    </div>

    <div class="form-grid">
      <label>
        Nome scenario
        <input type="text" bind:value={() => scenarioDraft.name, name => updateDraftFields(scenarioDraft, { name })} />
      </label>
      <label>
        Data elezione
        <input type="date" bind:value={() => scenarioDraft.electionDate, electionDate => updateDraftFields(scenarioDraft, { electionDate })} />
      </label>
      <label>
        Astensione elettori
        <input
          type="number"
          min="0"
          max="99"
          step="0.1"
          bind:value={() => scenarioDraft.abstentionShare, abstentionShare =>
            updateDraftFields(scenarioDraft, { abstentionShare, abstentionOverride: true })}
        />
      </label>
      <label class="checkbox">
        <input type="checkbox" bind:checked={() => scenarioDraft.abstentionOverride, abstentionOverride => updateDraftFields(scenarioDraft, { abstentionOverride })} />
        Usa astensione
      </label>
    </div>

    <div class="section-heading compact">
      <h3>Coalizioni</h3>
      <button type="button" onclick={addCoalition}>
        <Plus size={16} aria-hidden="true" />
        Aggiungi
      </button>
    </div>
    <div class="rows">
      {#each scenarioDraft.coalitions as coalition (coalition.id)}
        <div class="coalition-row">
          <input
            aria-label="Nome coalizione"
            type="text"
            value={coalition.name}
            oninput={(event) => updateCoalitionName(coalition.id, (event.currentTarget as HTMLInputElement).value)}
          />
          <input aria-label="Colore coalizione" type="color"
            bind:value={() => coalition.color, color => updateDraftFields(coalition, { color })} />
          <button type="button" aria-label={`Rimuovi coalizione ${coalition.name}`} disabled={scenarioDraft.coalitions.length <= 1} onclick={() => removeCoalition(coalition.id)}>
            <Trash2 size={16} aria-hidden="true" />
          </button>
        </div>
      {/each}
    </div>

    <div class="section-heading compact">
      <h3>Liste</h3>
      <button type="button" onclick={addList}>
        <Plus size={16} aria-hidden="true" />
        Aggiungi
      </button>
    </div>
    <div class="rows">
      <label class="checkbox">
        <input type="checkbox" role="switch" aria-label="Includi Altre liste" checked={scenarioDraft.lists.some(isOtherList)}
          onchange={e => commitScenarioDraft(setOtherListEnabled(scenarioDraft, e.currentTarget.checked))} />
        Includi Altre liste
      </label>
      {#each scenarioDraft.lists as list (list.id)}
        {#if isOtherList(list)}
          <div class="list-row other-list-row" data-testid="other-list-row"><span><span style:color={OTHER_LIST_COLOR} aria-hidden="true">●</span> Altre liste</span><span>Escluse dai seggi</span>
            <input aria-label="Quota Altre liste" type="number" min="0" max="100" step="0.1"
              bind:value={() => list.startingShare, startingShare => updateDraftFields(list, { startingShare, shareOverride: true })} />
            <label>
              <input type="checkbox" aria-label="Usa quota Altre liste"
                bind:checked={() => list.shareOverride, shareOverride => updateDraftFields(list, { shareOverride })} />
              Usa quota
            </label>
          </div>
        {:else}
        <div class="list-row">
          <input
            aria-label="Nome lista"
            type="text"
            value={list.name}
            oninput={event => commitScenarioDraft(renameRegionalErScenarioList(scenarioDraft, list.id, event.currentTarget.value))}
          />
          <select aria-label={`Coalizione ${list.name}`}
            bind:value={() => list.coalition, coalition => updateDraftFields(list, { coalition })}>
            {#each scenarioDraft.coalitions as coalition (coalition.id)}
              <option value={coalition.name}>{coalition.name}</option>
            {/each}
          </select>
          <input aria-label={`Colore ${list.name}`} type="color" bind:value={() => list.color, color => updateDraftFields(list, { color })} />
          <input
            aria-label="Quota iniziale"
            type="number"
            min="0"
            max="100"
            step="0.1"
            bind:value={() => list.startingShare, startingShare => updateDraftFields(list, { startingShare, shareOverride: true })}
          />
          <label class="checkbox small">
            <input aria-label={`Usa quota ${list.name}`} type="checkbox"
              bind:checked={() => list.shareOverride, shareOverride => updateDraftFields(list, { shareOverride })} />
            Usa
          </label>
          <button type="button" aria-label={`Rimuovi lista ${list.name}`} disabled={scenarioDraft.lists.length <= 1} onclick={() => removeList(list.id)}>
            <Trash2 size={16} aria-hidden="true" />
          </button>
        </div>
        {/if}
      {/each}
    </div>

    <button class="link-button" type="button" onclick={() => (showAdvancedScenario = !showAdvancedScenario)}>
      {showAdvancedScenario ? 'Nascondi impostazioni avanzate' : 'Impostazioni avanzate'}
    </button>

    {#if showAdvancedScenario}
      <div class="advanced">
        <details use:openDefaultDetails={true}>
          <summary>Corrispondenze storiche ({scenarioDraft.listCorrespondences.length})</summary>
          <div class="correspondence-list">
            {#each scenarioDraft.listCorrespondences as correspondence (correspondence.id)}
              <div class="correspondence-row">
                <span>{correspondence.pastElection} / {correspondence.pastList || '(vuota)'}</span>
                <select
                  aria-label="Destinazione corrispondenza"
                  value={correspondence.futureList}
                  onchange={(event) => updateCorrespondence(correspondence.id, { futureList: (event.currentTarget as HTMLSelectElement).value })}
                >
                  {#each [...scenarioDraft.lists.map((row) => row.name), regionalErAbstentionListName] as destination, i (i)}
                    <option value={destination}>{destination}</option>
                  {/each}
                </select>
                <input
                  aria-label="Fattore corrispondenza"
                  type="number"
                  min="0.001"
                  step="0.001"
                  value={correspondence.factor}
                  oninput={(event) => updateCorrespondence(correspondence.id, { factor: Number((event.currentTarget as HTMLInputElement).value) })}
                />
              </div>
            {/each}
          </div>
        </details>

        <details open>
          <summary>Quote locali ({scenarioDraft.localShareOverrides.length})</summary>
          <div class="local-editor">
            <label>
              Ambito quota locale
              <select bind:value={selectedLocalOverrideScope} aria-label="Ambito quota locale">
                <option value="municipality">Comune</option>
                <option value="province">Provincia</option>
                <option value="region">Regione</option>
              </select>
            </label>
            <label>
              Cerca localita
              <input type="text" bind:value={localOverrideSearch} aria-label="Cerca localita" />
            </label>
            {#if localOverrideSearchResults.length > 0}
              <div class="location-results" role="listbox" aria-label="Localita trovate">
                {#each localOverrideSearchResults as option (locationKey(option.scope, option.code))}
                  <button type="button" onclick={() => selectLocation(option)}>
                    <span>{option.label}</span>
                    <span>{option.sublabel}</span>
                  </button>
                {/each}
              </div>
            {/if}
            <label>
              Lista quota locale
              <select bind:value={selectedLocalOverrideList} aria-label="Lista quota locale">
                {#each scenarioDraft.lists as list (list.id)}
                  <option value={list.name}>{list.name}</option>
                {/each}
              </select>
            </label>
            <label>
              Quota locale da aggiungere
              <input type="number" min="0" max="100" step="0.1" bind:value={localOverrideShare} aria-label="Quota locale da aggiungere" />
            </label>
            <button type="button" disabled={!selectedLocalOverrideLocationCode || scenarioDraft.lists.length === 0} onclick={addSelectedLocalOverride}>
              <Plus size={16} aria-hidden="true" />
              Aggiungi quota locale
            </button>
          </div>

          <div class="local-groups">
            {#each localOverrideGroups as group (group.key)}
              <div class="local-group">
                <strong>{scopeLabel(group.scope)} {selectedLocationLabel(group.scope, group.locationCode)}</strong>
                <span>{group.totalShare.toFixed(1)}%</span>
                {#each group.overrides as override (override.id)}
                  <div class="local-row">
                    <select
                      aria-label={`Lista quota locale ${override.list}`}
                      value={override.list}
                      onchange={(event) => updateLocalOverride(override.id, { list: (event.currentTarget as HTMLSelectElement).value })}
                    >
                      {#each scenarioDraft.lists as list (list.id)}
                        <option value={list.name}>{list.name}</option>
                      {/each}
                    </select>
                    <input
                      aria-label={`Quota locale ${override.list}`}
                      type="number"
                      min="0"
                      max="100"
                      step="0.1"
                      value={override.startingShare}
                      oninput={(event) => updateLocalOverride(override.id, { startingShare: Number((event.currentTarget as HTMLInputElement).value) })}
                    />
                    <button type="button" aria-label={`Rimuovi quota locale ${override.list}`} onclick={() => removeLocalOverride(override.id)}>
                      <Trash2 size={16} aria-hidden="true" />
                    </button>
                  </div>
                {/each}
              </div>
            {/each}
          </div>
        </details>
      </div>
    {/if}
  </section>

  <section class="panel">
    <div class="section-heading">
      <h2>Risultati</h2>
      <div class="button-row">
        <button type="button" disabled={!lastResult} onclick={downloadResultsGzip}>
          <Download size={16} aria-hidden="true" />
          Scarica risultati compressi
        </button>
        <button type="button" disabled={!lastResult} onclick={downloadResultsCsv}>
          <Download size={16} aria-hidden="true" />
          Scarica risultati CSV
        </button>
        <button type="button" onclick={chooseResultFile}>
          <Upload size={16} aria-hidden="true" />
          Importa risultati
        </button>
      </div>
      <input
        data-testid="regional-result-file-input"
        bind:this={resultFileInput}
        class="hidden-input"
        type="file"
        accept=".json.gz,application/gzip"
        onchange={loadResultFile}
      />
    </div>

    <RegionalErResultCharts charts={resultCharts} />

    {#if resultScenarioChanged}
      <Notice severity="warning" role="alert" data-testid="regional-stale-result-warning">
        <p>
          <strong>Scenario modificato.</strong> I risultati mostrati si riferiscono allo scenario precedente.
          Riesegui la simulazione per aggiornarli oppure ripristina lo scenario associato ai risultati.
        </p>
        <div class="stale-result-actions">
          <button type="button" onclick={runSimulation} disabled={!canRun}>
            <Play size={16} aria-hidden="true" />
            Riesegui simulazione
          </button>
          <button type="button" onclick={restoreResultScenario} disabled={isBusy}>
            <RotateCcw size={16} aria-hidden="true" />
            Ripristina scenario dei risultati
          </button>
        </div>
      </Notice>
    {/if}

    {#if primaryTables.length === 0}
      <p class="empty">Esegui una simulazione regionale per vedere i risultati.</p>
    {:else}
      <div class="tables">
        {#each primaryTables as table (table.name)}
          <section class="table-block">
            <h3>{table.name}</h3>
            <ResultTableView {table} />
          </section>
        {/each}
      </div>
    {/if}

    {#if diagnosticTables.length > 0}
      <button class="link-button" type="button" onclick={() => (showDiagnostics = !showDiagnostics)}>
        {showDiagnostics ? 'Nascondi dettagli' : 'Mostra dettagli'}
      </button>
      {#if showDiagnostics}
        <div class="tables">
          {#each diagnosticTables as table (table.name)}
            <section class="table-block">
              <h3>{table.name}</h3>
              <ResultTableView {table} />
            </section>
          {/each}
        </div>
      {/if}
    {/if}
  </section>
</div>
</WorkspaceShell>

<style>

  .regional-content {
    margin-block-start: 1rem;
    display: grid;
    gap: 1rem;
  }

  .toolbar,
  .panel {
    background: var(--color-surface);
    border: 1px solid var(--color-border);
    border-radius: var(--radius-panel);
    padding: var(--space-4);
  }

  .toolbar {
    display: flex;
    justify-content: space-between;
    gap: 1rem;
    align-items: end;
  }


  h1,
  h2,
  h3,
  p {
    margin: 0;
  }

  h1 {
    margin-top: 0.35rem;
    font-size: 1.8rem;
    letter-spacing: 0;
  }

  .toolbar p,
  .empty {
    color: var(--color-text-muted);
    margin-top: 0.35rem;
  }

  .button-row,
  .section-heading,
  .form-grid,
  .coalition-row,
  .list-row,
  .local-editor,
  .local-row,
  .correspondence-row {
    display: flex;
    gap: 0.75rem;
    align-items: end;
    flex-wrap: wrap;
  }

  .section-heading {
    justify-content: space-between;
    margin-bottom: 1rem;
  }

  .section-heading.compact {
    margin: 1.25rem 0 0.75rem;
  }

  .form-grid {
    align-items: center;
  }

  label {
    display: grid;
    gap: 0.25rem;
    font-size: 0.8rem;
    color: var(--color-text-muted);
  }

  label :is(input, select) { color: var(--color-text); }

  input[type='number'] {
    width: 7rem;
  }

  button {
    min-height: 2.2rem;
    display: inline-flex;
    align-items: center;
    gap: var(--space-2);
  }


  .link-button {
    margin-top: 1rem;
    border: 0;
    padding: 0;
    min-height: auto;
    color: var(--color-accent);
    background: transparent;
  }

  .checkbox {
    display: flex;
    align-items: center;
    gap: 0.45rem;
  }

  .checkbox.small {
    font-size: 0.75rem;
  }

  .rows,
  .advanced,
  .tables,
  .local-groups,
  .correspondence-list {
    display: grid;
    gap: 0.65rem;
  }

  .list-row {
    display: grid;
    grid-template-columns: minmax(13rem, 1.2fr) minmax(9rem, 0.8fr) auto auto auto auto;
    align-items: center;
  }

  .coalition-row {
    display: grid;
    grid-template-columns: minmax(13rem, 1fr) auto auto;
    align-items: center;
    justify-content: start;
  }

  .stale-result-actions {
    display: flex;
    flex-wrap: wrap;
    gap: var(--space-2);
    margin-block-start: var(--space-2);
  }

  .hidden-input {
    display: none;
  }

  details {
    border-top: 1px solid var(--color-border);
    padding-top: 1rem;
  }

  summary {
    font-weight: 700;
  }

  .correspondence-list {
    margin-top: 0.75rem;
    max-height: 22rem;
    overflow: auto;
  }

  .correspondence-row {
    display: grid;
    grid-template-columns: minmax(16rem, 1.6fr) minmax(12rem, 1fr) 6rem;
    align-items: center;
  }

  .local-editor {
    margin-top: 0.75rem;
  }

  .location-results {
    display: grid;
    min-width: min(30rem, 100%);
    border: 1px solid var(--color-border);
    border-radius: var(--radius-control);
    overflow: hidden;
  }

  .location-results button {
    justify-content: space-between;
    border: 0;
    border-radius: 0;
    border-bottom: 1px solid var(--color-border);
  }

  .location-results button:focus-visible { outline-offset: -2px; }

  .location-results button:last-child {
    border-bottom: 0;
  }

  .location-results span:last-child {
    color: var(--color-text-muted);
    font-size: 0.78rem;
  }

  .local-group {
    border: 1px solid var(--color-border);
    border-radius: var(--radius-panel);
    padding: 0.75rem;
    display: grid;
    gap: 0.5rem;
  }

  .local-row {
    display: grid;
    grid-template-columns: minmax(12rem, 1fr) 7rem auto;
    align-items: center;
  }

  .table-block { min-inline-size: 0; --result-table-border: 1px solid var(--color-border); }

  .elapsed {
    color: var(--color-text-muted);
    font-variant-numeric: tabular-nums;
  }

  @media (max-width: 900px) {
    .toolbar {
      display: grid;
    }

    .list-row,
    .coalition-row,
    .correspondence-row,
    .local-row {
      grid-template-columns: 1fr;
    }
  }
  .list-row.other-list-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.75rem;
  }
  .other-list-row > span:first-child { min-width: 8rem; font-weight: 600; }
  .other-list-row > input { width: 6rem; }
  .other-list-row > label { display: flex; align-items: center; gap: 0.4rem; }
</style>
