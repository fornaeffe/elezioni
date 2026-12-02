<script lang="ts">
  import Notice from '$lib/ui/Notice.svelte';
  import { errorMessage } from '../core/operation-error';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { ScrutinyWarning, SimulationResult } from '../core/types';
  import { diagnosticGroupCounts, diagnosticScope, diagnosticTitle, diagnosticSeverityLabel } from '../core/diagnostic-messages';
  import ResultSection from './ResultSection.svelte';
  let { client, result, owner }: { client: ResultServiceClient; result: SimulationResult; owner: string } =
    $props();
  type MessagePage = { rows: ScrutinyWarning[]; total: number; severityCounts: { error: number; warning: number; info: number }; error?: string; offset: number };
  const pageSize = 50;
  let generalOffset = $state(0);
  let refreshVersion = $state(0);
  const resultId = $derived(result.storage?.id);
  const requested = $derived(result.benchmark.simulations);
  const processed = $derived(result.storage?.completedSimulations ?? 0);
  const localRows = $derived(result.warnings.filter((warning) => diagnosticScope(warning) !== 'simulation'));
  const localCounts = $derived(diagnosticGroupCounts(localRows));
  const localPage = $derived({
    rows: localRows.slice(generalOffset, generalOffset + pageSize),
    total: localRows.length,
    severityCounts: localCounts,
    offset: generalOffset,
  });

  async function loadPage(service: ResultServiceClient, resultId: string, owner: string, offset: number, version: number) {
    void version;
    try {
      const page = await service.call<Omit<MessagePage, 'error' | 'offset'>>('messages-general', { resultId, owner, offset });
      return { ...page, offset };
    } catch (error) {
      return { rows: [], total: 0, severityCounts: { error: 0, warning: 0, info: 0 }, error: errorMessage(error), offset };
    }
  }
  const remotePage = $derived(resultId ? await loadPage(client, resultId, owner, generalOffset, refreshVersion) : undefined);
</script>

{#snippet loadingGeneral()}<p role="status">Caricamento messaggi generali…</p>{/snippet}

{#snippet messagePage(general: MessagePage & { offset: number })}
  {#if general.error !== undefined}<Notice as="p" severity="error" role="status">{general.error}</Notice>
    <button type="button" onclick={() => refreshVersion++}>Riprova a caricare i messaggi generali</button>
  {:else}{#each general.rows as w, i (general.offset + i)}
    <Notice as="article" severity={w.severity ?? 'warning'}>
      <p class="scope">
        {diagnosticSeverityLabel(w.severity)} · {diagnosticScope(w) === 'global'
          ? 'Tutte le simulazioni'
          : diagnosticScope(w) === 'execution'
            ? 'Esecuzione'
            : 'Ambito non documentato nell’archivio'}
      </p>
      <h4>{diagnosticTitle(w.code)}</h4>
      <p>{w.message} (<code>{w.code}</code>)</p>
      {#if w.chamber}<p>· {w.chamber}</p>{/if}
      {#if w.lawReference}<p>Riferimento: {w.lawReference}</p>{/if}
      {#if w.todoReference}<p>{w.todoReference}</p>{/if}
    </Notice>
  {:else}<p>Nessun messaggio generale registrato.</p>{/each}
  {#if general.total > pageSize}<nav aria-label="Pagine messaggi generali">
      <button
        disabled={general.offset === 0}
        onclick={() => {
          generalOffset = general.offset - pageSize;
        }}
      >
        Generali precedenti
      </button>
      <span>{general.offset + 1}–{Math.min(general.offset + pageSize, general.total)} di {general.total}</span>
      <button
        disabled={general.offset + pageSize >= general.total}
        onclick={() => {
          generalOffset = general.offset + pageSize;
        }}
      >
        Generali successivi
      </button>
    </nav>{/if}{/if}
{/snippet}

<ResultSection
  title="Informazioni e avvisi generali"
  open={(result.storage?.id ? (remotePage?.severityCounts.error ?? 0) : localCounts.error) > 0}
  badges={[
    { severity: 'error', count: result.storage?.id ? (remotePage?.severityCounts.error ?? 0) : localCounts.error },
    { severity: 'warning', count: result.storage?.id ? (remotePage?.severityCounts.warning ?? 0) : localCounts.warning },
    { severity: 'info', count: result.storage?.id ? (remotePage?.severityCounts.info ?? 0) : localCounts.info },
  ]}
>
  <div class="entries">
    {#if result.storage?.state === 'interrupted'}<Notice as="div" severity="error">
        <strong>Calcolo interrotto: {processed}/{requested} simulazioni conservate.</strong>
        Le simulazioni non elaborate restano nel denominatore richiesto e non sono considerate prive di messaggi.
      </Notice>{/if}
    {#if resultId}
      {#if $effect.pending()}{@render loadingGeneral()}{:else if remotePage}{@render messagePage(remotePage)}{/if}
    {:else}
      {@render messagePage(localPage)}
    {/if}
  </div>
</ResultSection>

<style>
  .entries { display: grid; gap: var(--space-2); margin-block: var(--space-2); }
  h4 { margin-block: var(--space-2); }
  .scope { margin: 0; font-size: var(--text-small); font-weight: 600; }
  nav { display: flex; flex-wrap: wrap; align-items: center; gap: var(--space-2); margin-block: var(--space-3); }
</style>
