<script lang="ts">
  import { Download } from '@lucide/svelte';
  import type { InspectSimulation } from '../politics/result-inspection';
  import Notice from '$lib/ui/Notice.svelte';
  import { errorMessage } from '../core/operation-error';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { ScrutinyWarning, SimulationResult } from '../core/types';
  import { diagnosticChamber, diagnosticCopy, diagnosticOccurrence, diagnosticSeatLabel, diagnosticSeverityLabel } from './diagnostic-copy';
  import type { DiagnosticFilter } from '../core/diagnostic-messages';
  let {
    client,
    result,
    owner,
    filter,
    selected,
    onInspect,
    onClose,
  }: {
    client: ResultServiceClient;
    result: SimulationResult;
    owner: string;
    filter: DiagnosticFilter;
    selected: { code: string; severity: string };
    onInspect: InspectSimulation;
    onClose: () => void;
  } = $props();
  type IdPage = { ids: number[]; total: number };
  type ContextPage = { rows: ScrutinyWarning[]; total: number };
  let idOffset = $state(0),
    contextOffset = $state(0),
    reason = $state('');
  let idSearch = $state<number | undefined>(),
    inspecting = $state<number>();
  let detailFilter = $state.raw<DiagnosticFilter>({});
  let exportError = $state(''),
    exporting = $state(false);
  const resultId = $derived(result.storage?.id);
  const selectedFilter = $derived({ ...filter, ...selected, ...detailFilter });
  const processed = $derived(result.storage?.completedSimulations ?? 0);
  const instanceId = $props.id();
  const returnNavigation = new WeakMap<HTMLButtonElement, (() => void) | void>();
  function inspectionSource(element: HTMLButtonElement) {
    return () => {
      returnNavigation.get(element)?.();
      returnNavigation.delete(element);
    };
  }

  async function readPage<T>(query: Promise<T>) {
    try {
      return { data: await query };
    } catch (error) {
      return { error: errorMessage(error) };
    }
  }

  function applyDetails(event: SubmitEvent) {
    event.preventDefault();
    detailFilter = { reason, simulation: idSearch };
    idOffset = 0;
    contextOffset = 0;
    inspecting = undefined;
    exportError = '';
  }
  async function exportIds() {
    if (!result.storage) return;
    exporting = true;
    exportError = '';
    try {
      const file = await client.call<File>('messages-export', {
        resultId: result.storage.id,
        owner,
        filter: selectedFilter,
      });
      const url = URL.createObjectURL(file),
        link = document.createElement('a');
      link.href = url;
      link.download = 'r26-simulazioni-interessate.csv';
      link.click();
      setTimeout(() => URL.revokeObjectURL(url), 60000);
    } catch (e) {
      exportError = errorMessage(e);
    } finally {
      exporting = false;
    }
  }
</script>

{#snippet loadingIds()}<p role="status">Caricamento ID…</p>{/snippet}
{#snippet loadingContext()}<p role="status">Caricamento messaggi…</p>{/snippet}

<section aria-label="Simulazioni interessate">
  <header>
    <h3>Simulazioni interessate</h3>
    <button onclick={onClose} aria-label="Chiudi elenco delle simulazioni">Chiudi elenco</button>
  </header>
  <p>
    {diagnosticCopy(selected.code).title} ·
    <code>{selected.code}</code>
    · {diagnosticSeverityLabel(selected.severity)}
  </p>
  <form onsubmit={applyDetails}>
    <label>
      Cerca ID simulazione
      <input type="number" min="1" max={processed} step="1" bind:value={idSearch} />
    </label>
    <label>
      Filtra motivo originale
      <input type="search" bind:value={reason} />
    </label>
    <button>Filtra simulazioni</button>
    <button type="button" class="export" onclick={exportIds} disabled={exporting || !resultId}
      aria-label="Scarica tutti gli ID filtrati CSV" title="Scarica tutti gli ID filtrati CSV">
      <Download size={18} aria-hidden="true" />
    </button>
    {#if exporting}<span role="status">Preparazione CSV…</span>{/if}
  </form>
  {#if resultId}
    <svelte:boundary pending={loadingIds}>
      {@const response = await readPage(client.call<IdPage>('messages-ids', {
        resultId, owner, filter: selectedFilter, offset: idOffset,
      }))}
      {@const ids = response.data}
      {@const loading = $effect.pending() > 0}
      {#if loading}{@render loadingIds()}
      {:else if ids}<p>{ids.total} simulazioni interessate</p>
        <ul class="ids">
          {#each ids.ids as id (id)}<li>
              <strong>{id}</strong>
              <button
                aria-expanded={inspecting === id}
                aria-controls={`${instanceId}-messages-${id}`}
                onclick={() => {
                  inspecting = inspecting === id ? undefined : id;
                  contextOffset = 0;
                }}
              >
                Messaggi di {id}
              </button>
              <button {@attach inspectionSource} onclick={(event) => {
                const element = event.currentTarget;
                returnNavigation.get(element)?.();
                returnNavigation.set(element, onInspect(id, filter.chamber, element));
              }}>Risultato di {id}</button>
              {#if inspecting === id}<div id={`${instanceId}-messages-${id}`} class="simulation-messages">
                {@render simulationMessages(id)}
              </div>{/if}
            </li>{:else}<li>Nessuna simulazione corrisponde ai filtri.</li>{/each}
        </ul>
        {#if ids.total > 50}<nav aria-label="Pagine ID">
            <button
              disabled={idOffset === 0}
              onclick={() => {
                inspecting = undefined;
                idOffset -= 50;
              }}
            >
              ID precedenti
            </button>
            <span>{idOffset + 1}–{Math.min(idOffset + 50, ids.total)} di {ids.total}</span>
            <button
              disabled={idOffset + 50 >= ids.total}
              onclick={() => {
                inspecting = undefined;
                idOffset += 50;
              }}
            >
              ID successivi
            </button>
          </nav>{/if}
      {:else}<Notice as="p" severity="error" role="status">{response.error}</Notice>{/if}
    </svelte:boundary>
  {/if}
  {#if exportError}<Notice as="p" severity="error" role="status">{exportError}</Notice>{/if}
</section>

{#snippet simulationMessages(simulation: number)}
  {#if resultId}
    <h4>Messaggi della simulazione {simulation}</h4>
    <svelte:boundary pending={loadingContext}>
      {@const response = await readPage(client.call<ContextPage>('messages-context', {
        resultId, owner, filter: { ...selectedFilter, simulation }, offset: contextOffset,
      }))}
      {@const context = response.data}
      {#if $effect.pending()}{@render loadingContext()}
      {:else if context}<div class="contexts">{#each context.rows as w, i (contextOffset + i)}<Notice as="article" severity={w.severity ?? 'warning'}>
            {@const detail = diagnosticOccurrence(w)}
            <p>{detail}</p>
            {#if detail !== w.message}
              <details><summary>Testo originale</summary><p>{w.message}</p></details>
            {/if}
            <p>
              {w.occurrences ?? 1} occorrenze ·
              <code>{w.code}</code>
              {#if w.chamber}
                · {diagnosticChamber(w.chamber)}{/if}
            </p>
            {#if w.reason}<p>Motivo: {w.reason}</p>{/if}{#if w.lawReference}<p>
                Riferimento: {w.lawReference}
              </p>{/if}{#if w.interpretationId}<p>Interpretazione: {w.interpretationId}</p>{/if}{#if w.seatId}<p
              >
                {diagnosticSeatLabel(w.seatId)}
              </p>{/if}{#if w.drawContextId}<p>Sorteggio: {w.drawContextId}</p>{/if}{#if w.todoReference}<p>
                {w.todoReference}
              </p>{/if}
          </Notice>{/each}</div>
        {#if context.total > 50}<nav aria-label="Pagine contesti">
            <button
              disabled={contextOffset === 0}
              onclick={() => {
                contextOffset -= 50;
              }}
            >
              Contesti precedenti
            </button>
            <span>{contextOffset + 1}–{Math.min(contextOffset + 50, context.total)} di {context.total}</span>
            <button
              disabled={contextOffset + 50 >= context.total}
              onclick={() => {
                contextOffset += 50;
              }}
            >
              Contesti successivi
            </button>
          </nav>{/if}
      {:else}<Notice as="p" severity="error" role="status">{response.error}</Notice>{/if}
    </svelte:boundary>
  {/if}
{/snippet}

<style>
  form, nav { display: flex; flex-wrap: wrap; gap: var(--space-3); margin-block: var(--space-3); }
  form { align-items: end; }
  nav { align-items: center; }
  label { display: grid; gap: var(--space-1); max-inline-size: 100%; }
  .ids { padding-inline-start: 1.3rem; }
  .ids li { margin-block: var(--space-2); }
  .contexts { display: grid; gap: var(--space-2); }
  header { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: var(--space-2); }
  h3 { margin: 0; }
  .export { display: inline-flex; align-items: center; justify-content: center; }
  .simulation-messages { margin-block: var(--space-2); padding-inline-start: var(--space-3); border-inline-start: 1px solid var(--color-border); }
</style>
