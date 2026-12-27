<script lang="ts">
  import type { StoredResult } from '../core/result-record-types';
  import type { ResultServiceClient } from '../core/result-service-client';
  import DiagnosticMessages from '../results/DiagnosticMessages.svelte';
  import PoliticsResultStatistics from './PoliticsResultStatistics.svelte';
  import PoliticsResultTables from './PoliticsResultTables.svelte';

  let { record, client }: { record: StoredResult; client: ResultServiceClient } = $props();
</script>

<div class="session-results">
  <DiagnosticMessages {client} result={record.result} owner={record.owner} />
  <PoliticsResultStatistics
    {client}
    resultId={record.id}
    owner={record.owner}
    scrutinyId={record.politics!.run.execution.scrutiny.id}
    scenario={record.politics!.run.executedScenario}
  />
  <PoliticsResultTables {record} {client} />
</div>

<style>
  .session-results {
    min-width: 0;
  }
</style>
