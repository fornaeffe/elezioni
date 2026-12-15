<script lang="ts">
  import { tick } from 'svelte';
  import type { StoredResult } from '../core/result-store';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { ResultInspection } from './result-inspection';
  import DiagnosticMessages from '../results/DiagnosticMessages.svelte';
  import PoliticsResultStatistics from './PoliticsResultStatistics.svelte';
  import PoliticsResultTables from './PoliticsResultTables.svelte';
  import ReformSingleSimulationSeats from './reform-2026/ReformSingleSimulationSeats.svelte';

  let { record, client }: { record: StoredResult; client: ResultServiceClient } = $props();
  let inspection = $state.raw<ResultInspection>();
  let destination: HTMLDivElement;
  let returnSource = $state<HTMLButtonElement>();
  function inspect(simulation: number, chamber?: string, source?: HTMLButtonElement) {
    const request = { simulation, chamber };
    inspection = request;
    returnSource = source;
    void tick().then(() => {
      if (inspection === request) destination.scrollIntoView({ block: 'start' });
    });
    return () => { if (returnSource === source) returnSource = undefined; };
  }
  async function returnToSource() {
    const source = returnSource;
    if (source?.isConnected) {
      for (let ancestor = source.parentElement; ancestor; ancestor = ancestor.parentElement) {
        if (ancestor instanceof HTMLDetailsElement) ancestor.open = true;
      }
      await tick();
      source.scrollIntoView({ block: 'center' });
      source.focus({ preventScroll: true });
    }
    returnSource = undefined;
  }
</script>

<div class="session-results">
  <DiagnosticMessages {client} result={record.result} owner={record.owner} onInspect={inspect} />
  <PoliticsResultStatistics
    {client}
    resultId={record.id}
    owner={record.owner}
    scrutinyId={record.politics!.run.execution.scrutiny.id}
    lists={record.politics!.run.executedScenario.subjects.lists}
  />
  <div bind:this={destination} class="inspection-destination">
    {#if returnSource}<button onclick={returnToSource}>Torna alla simulazione nell’elenco</button>{/if}
    {#if record.politics!.run.execution.scrutiny.id === 'politiche-reform-2026-v1'}
      <ReformSingleSimulationSeats {record} {client} {inspection} />
    {/if}
    <PoliticsResultTables {record} {client} {inspection} />
  </div>
</div>

<style>
  .session-results {
    min-width: 0;
  }
</style>
