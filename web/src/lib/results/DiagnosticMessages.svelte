<script lang="ts">
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { SimulationResult } from '../core/simulation-result';
  import GeneralMessages from './GeneralMessages.svelte';
  import SimulationMessages from './SimulationMessages.svelte';

  let {
    client,
    result,
    owner,
  }: {
    client: ResultServiceClient;
    result: SimulationResult;
    owner: string;
  } = $props();
</script>

<div class="messages" aria-label="Avvisi riforma">
  <GeneralMessages {client} {result} {owner} />
  <SimulationMessages {client} {result} {owner} />
</div>

<style>
  .messages { min-inline-size: 0; margin-block: var(--space-4); }
</style>
