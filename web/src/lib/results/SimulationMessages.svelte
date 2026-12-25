<script lang="ts">
  import { onMount } from 'svelte';
  import type { InspectSimulation } from '../politics/result-inspection';
  import Notice from '$lib/ui/Notice.svelte';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { SimulationResult } from '../core/types';
  import { diagnosticSeverityLabel } from './diagnostic-copy';
  import type { DiagnosticFilter } from '../core/diagnostic-messages';
  import type { MessageSummary } from '../core/stored-diagnostics';
  import ResultSection from './ResultSection.svelte';
  import AffectedSimulations from './AffectedSimulations.svelte';
  import { createMessageQuery } from './message-query.svelte';
  let {
    client,
    result,
    owner,
    onInspect,
  }: {
    client: ResultServiceClient;
    result: SimulationResult;
    owner: string;
    onInspect: InspectSimulation;
  } = $props();
  let summaryOffset = $state(0);
  let open = $state<boolean>();
  let severity = $state(''),
    chamber = $state(''),
    text = $state('');
  let filter = $state.raw<DiagnosticFilter>({});
  let selected = $state<{ code: string; severity: string }>();
  let descriptionOpen = $state(false);
  let simulationsOpen = $state(false);
  const instanceId = $props.id();
  let simulationTrigger: HTMLButtonElement | undefined;
  const requested = $derived(result.benchmark.simulations);
  const processed = $derived(result.storage?.completedSimulations ?? 0);
  const pct = (n: number, denominator: number) =>
    denominator
      ? `${((100 * n) / denominator).toLocaleString('it-IT', { maximumFractionDigits: 2 })}%`
      : 'Non disponibile';
  const query = createMessageQuery((resultId: string, appliedFilter: DiagnosticFilter, offset: number) =>
    client.call<MessageSummary>('messages-summary', { resultId, owner, filter: appliedFilter, offset }),
  );
  const summary = $derived(query.error === undefined ? query.data : undefined);
  const counts = $derived(query.severityCounts);

  function loadSummary(offset: number) {
    const resultId = result.storage?.id;
    if (!resultId) return;
    selected = undefined;
    descriptionOpen = false;
    simulationsOpen = false;
    summaryOffset = offset;
    void query.run(resultId, filter, offset);
  }

  onMount(() => { loadSummary(0); });

  function applyFilter(event: SubmitEvent) {
    event.preventDefault();
    filter = { severity, chamber, text };
    selected = undefined;
    loadSummary(0);
  }
  function select(code: string, severity: string, section: 'description' | 'simulations') {
    if (selected?.code !== code || selected.severity !== severity) {
      selected = { code, severity };
      descriptionOpen = false;
      simulationsOpen = false;
    }
    if (section === 'description') descriptionOpen = !descriptionOpen;
    else simulationsOpen = !simulationsOpen;
  }
</script>

<ResultSection
  title="Messaggi delle simulazioni"
  open={open ?? ((counts?.error ?? 0) > 0)}
  onToggle={(value) => { open = value; }}
  badges={[
    { severity: 'error', count: counts?.error ?? 0 },
    { severity: 'warning', count: counts?.warning ?? 0 },
    { severity: 'info', count: counts?.info ?? 0 },
  ]}
>
    <form onsubmit={applyFilter}>
      <label>
        Gravità dei messaggi
        <select bind:value={severity}>
          <option value="">Tutte</option>
          <option value="error">Errori</option>
          <option value="warning">Avvisi</option>
          <option value="info">Informazioni</option>
        </select>
      </label>
      <label>
        Ramo dei messaggi
        <select bind:value={chamber} disabled={!query.data}>
          <option value="">Tutti</option>
          <option value="camera">Camera</option>
          <option value="senato">Senato</option>
        </select>
      </label>
      <label>
        Cerca nei messaggi
        <input type="search" bind:value={text} />
      </label>
      <button>Filtra messaggi</button>
    </form>
    {#if query.loading}<p role="status">Caricamento riepilogo messaggi…</p>
    {:else if summary}
      <p class="totals">
        {#each ['error', 'warning', 'info'] as s (s)}<span>
            {diagnosticSeverityLabel(s)}: {summary.totals[s as keyof typeof summary.totals].simulations}/{requested} · {summary.totals[s as keyof typeof summary.totals].occurrences} occorrenze
          </span>{/each}
      </p>
      <div class="scroll">
        <table>
          <caption>Riepilogo dei messaggi</caption>
          <colgroup><col class="severity" /><col /><col class="simulations" /><col class="occurrences" /></colgroup>
          <thead>
            <tr>
              <th>Gravità</th>
              <th>Messaggio</th>
              <th>Simulazioni interessate</th>
              <th>Occorrenze</th>
            </tr>
          </thead>
          <tbody>
            {#each summary.groups as group (group.severity + group.code)}
              {@const active = selected?.code === group.code && selected.severity === group.severity}
              {@const panelId = `${instanceId}-${group.severity}-${group.code}`}
              <tr class={{ expanded: active && (descriptionOpen || simulationsOpen) }}>
                <td>{diagnosticSeverityLabel(group.severity)}</td>
                <td>
                  <button class="disclosure" aria-expanded={active && descriptionOpen}
                    aria-controls={`${panelId}-description`}
                    onclick={() => select(group.code, group.severity, 'description')}>
                    <span aria-hidden="true">{active && descriptionOpen ? '▾' : '▸'}</span> {group.title}
                  </button>
                </td>
                <td>
                  <button
                      class="disclosure"
                      aria-expanded={active && simulationsOpen}
                      aria-controls={`${panelId}-simulations`}
                      onclick={(event) => {
                        simulationTrigger = event.currentTarget;
                        select(group.code, group.severity, 'simulations');
                      }}
                      aria-label={`Simulazioni per ${group.code} (${group.severity})`}
                    >
                      <span aria-hidden="true">{active && simulationsOpen ? '▾' : '▸'}</span> {group.simulations}/{requested} · {pct(group.simulations, requested)}
                    </button>
                    {#if processed < requested}<small>
                        {pct(group.simulations, processed)} delle conservate
                      </small>{/if}
                </td>
                <td>{group.occurrences}</td>
              </tr>
              {#if active && (descriptionOpen || simulationsOpen)}
                <tr class="expansion"><td colspan="4">
                  <div class="expanded-content">
                    {#if descriptionOpen}<div id={`${panelId}-description`}>
                      <p>{group.description} (<code>{group.code}</code>)</p>
                    </div>{/if}
                    {#if simulationsOpen && selected}
                      <div id={`${panelId}-simulations`}>
                        {#key selected}
                          <AffectedSimulations {client} {result} {owner} {filter} {selected} {onInspect}
                            onClose={() => {
                              simulationsOpen = false;
                              simulationTrigger?.focus();
                            }} />
                        {/key}
                      </div>
                    {/if}
                  </div>
                </td></tr>
              {/if}
              {:else}<tr><td colspan="4">Nessun messaggio corrisponde ai filtri.</td></tr>{/each}
          </tbody>
        </table>
      </div>
      {#if summary.groupCount > 50}<nav aria-label="Pagine riepilogo">
          <button
            disabled={summaryOffset === 0}
            onclick={() => loadSummary(summaryOffset - 50)}
          >
            Riepilogo precedente
          </button>
          <span>
            {summaryOffset + 1}–{Math.min(summaryOffset + 50, summary.groupCount)} di {summary.groupCount}
          </span>
          <button
            disabled={summaryOffset + 50 >= summary.groupCount}
            onclick={() => loadSummary(summaryOffset + 50)}
          >
            Riepilogo successivo
          </button>
        </nav>{/if}
    {:else if query.error !== undefined}<Notice as="p" severity="error" role="status">{query.error}</Notice>
    {:else if !result.storage?.id}<p>
        Riepilogo delle simulazioni non disponibile: esecuzione non avviata.
      </p>{/if}
</ResultSection>

<style>
  form, nav, .totals { display: flex; flex-wrap: wrap; align-items: end; gap: var(--space-3); }
  nav { align-items: center; margin-block: var(--space-3); }
  label { display: grid; gap: var(--space-1); max-inline-size: 100%; }
  small { display: block; }
  .scroll { overflow: auto; }
  table { inline-size: 100%; min-inline-size: 40rem; table-layout: fixed; border-collapse: collapse; }
  caption { padding-block: var(--space-3); text-align: start; font-weight: 600; }
  th, td {
    padding: var(--space-2);
    border-block-end: 1px solid var(--color-border);
    text-align: start;
    vertical-align: top;
    overflow-wrap: anywhere;
  }
  col.severity { width: 7rem; }
  col.simulations { width: 14rem; }
  col.occurrences { width: 7rem; }
  th:last-child, td:last-child:not([colspan]) { text-align: end; font-variant-numeric: tabular-nums; }
  .disclosure { display: block; padding: 0; border: 0; background: transparent; color: inherit; text-align: start; font: inherit; }
  .disclosure:hover { text-decoration: underline; }
  tr.expanded > td { border-block-end: 0; }
  tr.expanded, .expansion { background: var(--color-surface-muted); }
  .expanded-content { min-inline-size: 0; padding: var(--space-2); }
</style>
