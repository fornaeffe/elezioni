<script lang="ts">
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import { errorDiagnostic } from '../core/operation-error';
  import PoliticsMajorityValues from './PoliticsMajorityValues.svelte';
  import PoliticsMajoritySuggestions from './PoliticsMajoritySuggestions.svelte';
  let { client, resultId, owner, catalogue, ids, result, onSelect }: {
    client: ResultServiceClient; resultId: string; owner: string; catalogue: MajorityCatalogue;
    ids: readonly string[]; result: Promise<MajorityResult> | null; onSelect: (ids: readonly string[]) => void;
  } = $props();
</script>

{#snippet failure(message: string, error: unknown)}
  <p role="alert">{message}</p>
  <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error,'RESULT_SERVICE_ERROR'),null,2)}</pre></details>
{/snippet}

<section aria-label="Maggioranza selezionata">
  <h4>Maggioranza selezionata:</h4>
  <p>{ids.length ? catalogue.units.filter(u => ids.includes(u.id)).map(u => u.name).join(' + ') : 'nessuna unità'}.</p>
  <div aria-live="polite" aria-atomic="true">
    {#if result}
      {#await result}<p role="status">Aggiornamento della maggioranza…</p>
      {:then value}<PoliticsMajorityValues result={value} />
      {:catch error}{@render failure('Impossibile calcolare la maggioranza. Riprova modificando la selezione.',error)}{/await}
    {:else}<p>Seleziona almeno una voce nel Parlamento o nella legenda per calcolare la maggioranza.</p>{/if}
  </div>
  {#key catalogue.simulation}
    <PoliticsMajoritySuggestions {client} {resultId} {owner} {catalogue} {onSelect} />
  {/key}
</section>
<style>
  section { border-block-start: 1px solid var(--color-border); margin-block-start: var(--space-4); padding-block-start: var(--space-4); }
  h4 { margin-block: 0 var(--space-3); }
  p { font-size: var(--text-small); overflow-wrap: anywhere; }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
