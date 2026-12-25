<script lang="ts">
  import type { StoredResult } from '../../core/result-store';
  import type { ResultServiceClient } from '../../core/result-service-client';
  import type { ResultTable } from '../../core/types';
  import type { ResultInspection } from '../result-inspection';
  import ResultSection from '../../results/ResultSection.svelte';
  import { buildReformSeatChart } from './result-presentation';

  let {
    record,
    client,
    inspection,
  }: {
    record: StoredResult;
    client: ResultServiceClient;
    inspection?: ResultInspection;
  } = $props();
  type View = {
    open: boolean;
    run: number | undefined;
    chamber: string;
  };
  type ChartPage = { table?: ResultTable; error?: string };
  let view = $derived<View>({
    open: inspection !== undefined,
    run: inspection?.simulation ?? 1,
    chamber: inspection?.chamber ?? 'camera',
  });
  const chartTableIndex = $derived(
    record.result.storage?.tables.findIndex((t) => t.name === 'Seat entitlement and election locations') ?? -1,
  );

  function updateView(patch: Partial<View>) {
    view = { ...view, ...patch };
  }

  async function readChart(
    service: ResultServiceClient,
    resultId: string,
    owner: string,
    tableIndex: number,
    run: number | undefined,
    simulations: number,
  ): Promise<ChartPage> {
    if (tableIndex < 0 || run === undefined || !Number.isSafeInteger(run) || run < 1 || run > simulations) {
      return {};
    }
    try {
      const table = await service.call<ResultTable>('page', {
        resultId,
        owner,
        table: tableIndex,
        offset: 0,
        limit: 1000,
        simulation: run,
      });
      return { table };
    } catch (e) {
      return { error: String(e) };
    }
  }
</script>

{#snippet loadingChart()}<p role="status">Caricamento grafico…</p>{/snippet}

<ResultSection
  title="Seggi della singola simulazione"
  open={view.open}
  onToggle={(open) => updateView({ open })}
>
  {#if view.open}
    <div class="controls">
      <label>
        Simulazione grafico
        <input
          type="number"
          min="1"
          max={record.result.benchmark.simulations}
          step="1"
          value={view.run ?? ''}
          onchange={(event) =>
            updateView({
              run: Number.isNaN(event.currentTarget.valueAsNumber)
                ? undefined
                : event.currentTarget.valueAsNumber,
            })}
        />
      </label>
      <label>
        Ramo grafico
        <select
          value={view.chamber}
          onchange={(event) => updateView({ chamber: event.currentTarget.value })}
        >
          <option value="camera">Camera</option>
          <option value="senato">Senato</option>
        </select>
      </label>
    </div>
    <svelte:boundary pending={loadingChart}>
      {@const page = await readChart(
        client,
        record.id,
        record.owner,
        chartTableIndex,
        view.run,
        record.result.benchmark.simulations,
      )}
      {@const loading = $effect.pending() > 0}
      {@const chart = buildReformSeatChart(
        page.table,
        view.chamber,
        view.run ?? 0,
        record.politics!.run.executedScenario,
      )}
      {#if loading}<p role="status">Caricamento grafico…</p>
      {:else}
        {#if page.error !== undefined}<p role="alert">{page.error}</p>{/if}
        <figure aria-label="Seggi per categoria e titolare">
          <figcaption>Simulazione {view.run}, {view.chamber}</figcaption>
          {#each chart as bar (bar.id)}<div>
              {bar.label}
              <span
                class="seat-track"
                role="meter"
                aria-label={bar.label}
                aria-valuemin="0"
                aria-valuemax={view.chamber === 'camera' ? 392 : 196}
                aria-valuenow={bar.seats}
              >
                <span
                  style:width={`${(100 * bar.seats) / (view.chamber === 'camera' ? 392 : 196)}%`}
                  style:background={bar.color}
                ></span>
              </span>
              {bar.seats}
            </div>
          {:else}<p>Seggi non disponibili: consultare gli stadi e i blocchi della simulazione.</p>{/each}
        </figure>
      {/if}
    </svelte:boundary>
  {/if}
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
  .seat-track {
    display: inline-block;
    width: 10rem;
    max-width: 100%;
    height: 0.75rem;
    background: var(--color-track);
    border-radius: 1rem;
    overflow: hidden;
    vertical-align: middle;
  }
  .seat-track > span {
    display: block;
    height: 100%;
  }
</style>
