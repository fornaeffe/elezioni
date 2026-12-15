<script lang="ts">
  import type { StoredResult } from '../core/result-store';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { ResultTable } from '../core/types';
  import type { ResultInspection } from './result-inspection';
  import ResultTableView from '../workspaces/ResultTable.svelte';
  import ResultSection from '$lib/results/ResultSection.svelte';

  let {
    record,
    client,
    inspection,
  }: {
    record: StoredResult;
    client: ResultServiceClient;
    inspection?: ResultInspection;
  } = $props();
  type Controls = { offset: number; simulation: number | undefined };
  type Page = { table?: ResultTable; error?: string };
  let index = $state(0);
  let open = $derived(inspection !== undefined);
  let controls = $derived<Controls>({ offset: 0, simulation: inspection?.simulation });
  const descriptor = $derived(record.result.storage?.tables[index]);
  const pageRequest = $derived({
    index,
    offset: controls.offset,
    simulation: controls.simulation,
    hasTable: descriptor !== undefined,
  });

  function updateControls(patch: Partial<Controls>) {
    controls = { ...controls, ...patch };
  }

  async function readPage(
    service: ResultServiceClient,
    resultId: string,
    owner: string,
    request: typeof pageRequest,
  ): Promise<Page> {
    if (!request.hasTable) return {};
    try {
      const table = await service.call<ResultTable>('page', {
        resultId,
        owner,
        table: request.index,
        offset: request.offset,
        simulation: request.simulation,
      });
      return { table };
    } catch (e) {
      return { error: String(e) };
    }
  }
</script>

{#snippet loadingPage()}<p role="status">Caricamento pagina…</p>{/snippet}

<ResultSection title="Tabelle" bind:open>
  <label>
    Tabella dei risultati
    <select
      value={index}
      onchange={(event) => {
        index = Number(event.currentTarget.value);
        updateControls({ offset: 0 });
      }}
    >
      {#each record.result.storage?.tables ?? [] as t, i (i)}<option value={i}>
          {t.name} ({t.rows})
        </option>{/each}
    </select>
  </label>
  <label>
    Simulazione (vuoto = tutte)
    <input
      type="number"
      min="1"
      max={record.result.benchmark.simulations}
      value={controls.simulation ?? ''}
      onchange={(event) =>
        updateControls({
          simulation: Number.isNaN(event.currentTarget.valueAsNumber)
            ? undefined
            : event.currentTarget.valueAsNumber,
          offset: 0,
        })}
    />
  </label>
  <svelte:boundary pending={loadingPage}>
    {@const page = await readPage(client, record.id, record.owner, pageRequest)}
    {@const loading = $effect.pending() > 0}
    <div class="controls">
      <button
        disabled={loading || controls.offset === 0}
        onclick={() => updateControls({ offset: Math.max(0, controls.offset - 50) })}
      >
        Pagina precedente
      </button>
      <span>
        Righe {controls.offset + 1}–{controls.offset + (loading ? 0 : (page.table?.rows.length ?? 0))} di {descriptor?.rows ?? 0}
      </span>
      <button
        disabled={loading || (page.table?.rows.length ?? 0) < 50}
        onclick={() => updateControls({ offset: controls.offset + 50 })}
      >
        Pagina successiva
      </button>
    </div>
    {#if loading}<p role="status">Caricamento pagina…</p>
    {:else if page.error !== undefined}<p role="alert">{page.error}</p>
    {:else if page.table}<ResultTableView table={page.table} />{/if}
  </svelte:boundary>
</ResultSection>

<style>
  label {
    display: grid;
    gap: 0.4rem;
    margin: 0.75rem 0;
  }
  .controls {
    display: flex;
    flex-wrap: wrap;
    gap: 0.5rem;
    align-items: center;
  }
</style>
