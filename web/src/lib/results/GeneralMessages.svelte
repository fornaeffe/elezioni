<script lang="ts">
  import { onMount } from 'svelte';
  import Notice from '$lib/ui/Notice.svelte';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { ScrutinyWarning } from '../core/diagnostics';
  import type { SimulationResult } from '../core/simulation-result';
  import { diagnosticGroupCounts, diagnosticScope, type DiagnosticGroupCounts } from '../core/diagnostic-messages';
  import { diagnosticChamber, diagnosticCopy, diagnosticSeverityLabel } from './diagnostic-copy';
  import { createMessageQuery } from './message-query.svelte';
  import ResultSection from './ResultSection.svelte';
  let { client, result, owner }: { client: ResultServiceClient; result: SimulationResult; owner: string } =
    $props();
  type MessagePage = { rows: ScrutinyWarning[]; total: number; offset: number };
  const pageSize = 50;
  let generalOffset = $state(0);
  let open = $state<boolean>();
  const resultId = $derived(result.storage?.id);
  const requested = $derived(result.benchmark.simulations);
  const processed = $derived(result.storage?.completedSimulations ?? 0);
  const localRows = $derived(resultId ? [] : result.warnings.filter((warning) => diagnosticScope(warning) !== 'simulation'));
  const localPage = $derived({
    rows: localRows.slice(generalOffset, generalOffset + pageSize),
    total: localRows.length,
    offset: generalOffset,
  });

  const query = createMessageQuery(async (id: string, offset: number) => {
    const page = await client.call<Omit<MessagePage, 'offset'> & { severityCounts: DiagnosticGroupCounts }>(
      'messages-general', { resultId: id, owner, offset },
    );
    return { ...page, offset };
  });
  const general = $derived(resultId ? query.data : localPage);
  const counts = $derived(resultId ? query.severityCounts : diagnosticGroupCounts(localRows));

  function loadPage(offset: number) {
    if (query.loading) return;
    generalOffset = offset;
    if (resultId) void query.run(resultId, offset);
  }

  onMount(() => { loadPage(0); });
</script>

{#snippet messagePage(general: MessagePage)}
  {#each general.rows as w, i (general.offset + i)}
    {@const copy = diagnosticCopy(w.code)}
    {@const detail = copy.formatDetails?.(w) ?? (diagnosticScope(w) === 'execution' || copy.title === w.code ? w.message : copy.description)}
    <Notice as="article" severity={w.severity ?? 'warning'}>
      <p class="scope">
        {diagnosticSeverityLabel(w.severity)} · {diagnosticScope(w) === 'global'
          ? 'Tutte le simulazioni'
          : diagnosticScope(w) === 'execution'
            ? 'Esecuzione'
            : 'Ambito non documentato nell’archivio'}
      </p>
      <h4>{copy.title}</h4>
      <p>{detail} (<code>{w.code}</code>)</p>
      {#if w.chamber}<p>· {diagnosticChamber(w.chamber)}</p>{/if}
      {#if w.lawReference}<p>Riferimento: {w.lawReference}</p>{/if}
      {#if w.todoReference}<p>{w.todoReference}</p>{/if}
    </Notice>
  {:else}<p>Nessun messaggio generale registrato.</p>{/each}
  {#if general.total > pageSize}<nav aria-label="Pagine messaggi generali">
      <button
        aria-disabled={query.loading}
        disabled={general.offset === 0}
        onclick={() => loadPage(general.offset - pageSize)}
      >
        Generali precedenti
      </button>
      <span>{general.offset + 1}–{Math.min(general.offset + pageSize, general.total)} di {general.total}</span>
      <button
        aria-disabled={query.loading}
        disabled={general.offset + pageSize >= general.total}
        onclick={() => loadPage(general.offset + pageSize)}
      >
        Generali successivi
      </button>
    </nav>{/if}
{/snippet}

<ResultSection
  title="Informazioni e avvisi generali"
  open={open ?? ((counts?.error ?? 0) > 0)}
  onToggle={(value) => { open = value; }}
  badges={[
    { severity: 'error', count: counts?.error ?? 0 },
    { severity: 'warning', count: counts?.warning ?? 0 },
    { severity: 'info', count: counts?.info ?? 0 },
  ]}
>
  <div class="entries">
    {#if result.storage?.state === 'interrupted'}<Notice as="div" severity="error">
        <strong>Calcolo interrotto: {processed}/{requested} simulazioni eseguite.</strong>
        Le simulazioni non elaborate restano nel denominatore richiesto e non sono considerate prive di messaggi.
      </Notice>{/if}
    {#if general}{@render messagePage(general)}{/if}
    {#if query.loading}
      <p role="status">Caricamento messaggi generali…</p>
    {:else if query.error !== undefined}
      <Notice as="p" severity="error" role="status">{query.error}</Notice>
      <button type="button" onclick={() => loadPage(generalOffset)}>Riprova a caricare i messaggi generali</button>
    {/if}
  </div>
</ResultSection>

<style>
  .entries { display: grid; gap: var(--space-2); margin-block: var(--space-2); }
  h4 { margin-block: var(--space-2); }
  .scope { margin: 0; font-size: var(--text-small); font-weight: 600; }
  nav { display: flex; flex-wrap: wrap; align-items: center; gap: var(--space-2); margin-block: var(--space-3); }
</style>
