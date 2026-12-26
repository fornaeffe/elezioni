<script lang="ts">
  import { onDestroy } from 'svelte';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import { errorDiagnostic } from '../core/operation-error';
  import PoliticsMajorityValues from './PoliticsMajorityValues.svelte';
  let { client, resultId, owner, catalogue, ids, active, onSelect }: {
    client: ResultServiceClient; resultId: string; owner: string; catalogue: MajorityCatalogue;
    ids: readonly string[]; active: boolean; onSelect: (ids: readonly string[]) => void;
  } = $props();
  let cancelJob: (() => void) | undefined;
  let suggestions = $state<Promise<{ catalogue: MajorityCatalogue; results: MajorityResult[]; conservative: boolean }> | null>(null);
  const result = $derived(active && ids.length ? client.call<MajorityResult>('statistics-majority',{resultId,owner,majorityUnits:[...ids]}) : null);
  function search() {
    cancel();
    // Teardown can run after the parent has cleared or replaced the viewed session.
    const request = { resultId, owner, majorityJob: crypto.randomUUID() };
    const jobClient = client;
    cancelJob = () => { void jobClient.call('statistics-majority-cancel', request).catch(() => {}); };
    suggestions = jobClient.call('statistics-majority-suggestions', request);
  }
  function cancel() {
    const cancelPending = cancelJob;
    cancelJob = undefined;
    cancelPending?.();
    suggestions = null;
  }
  onDestroy(cancel);
</script>

{#snippet failure(message: string, error: unknown)}
  <p role="alert">{message}</p>
  <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error,'RESULT_SERVICE_ERROR'),null,2)}</pre></details>
{/snippet}

<section aria-label="Compositore di maggioranze">
  <h4>Compositore di maggioranze</h4>
  <p>Componi un gruppo di eletti. Estero e senatori a vita sono esclusi; le soglie restano fisse anche con seggi vacanti.
    Le percentuali usano tutte le simulazioni richieste; ≥ indica un minimo confermato.</p>
  <p>Selezione: {ids.length ? catalogue.units.filter(u => ids.includes(u.id)).map(u => u.name).join(' + ') : 'nessuna unità'}.</p>
  <button onclick={() => onSelect([])} disabled={!ids.length}>Svuota selezione</button>
  <div aria-live="polite" aria-atomic="true">
    {#if result}
      {#await result}<p role="status">Aggiornamento della maggioranza…</p>
      {:then value}<PoliticsMajorityValues result={value} />
      {:catch error}{@render failure('Impossibile calcolare la maggioranza. Riprova modificando la selezione.',error)}{/await}
    {:else}<p>Seleziona almeno una voce nel Parlamento o nella legenda per calcolare la maggioranza.</p>{/if}
  </div>
  <button onclick={search}>Mostra combinazioni suggerite</button>
  {#if suggestions}
    <p>Al massimo 20 combinazioni, per numero di unità crescente e poi somma degli eletti medi decrescente.
      La maggioranza in media non garantisce una probabilità superiore al 50%.</p>
    {#await suggestions}
      <p role="status">Ricerca delle combinazioni…</p><button onclick={cancel}>Annulla ricerca</button>
    {:then response}
      {#if response.conservative}<p>Ricerca conservativa: medie incomplete o minimi confermati. Alcune combinazioni potrebbero non essere proposte.</p>{/if}
      <ol>
        {#each response.results as suggestion (JSON.stringify(suggestion.ids))}
          <li>
            <h5>{suggestion.ids.map(id=>catalogue.units.find(u=>u.id===id)!.name).join(' + ')}</h5>
            <PoliticsMajorityValues result={suggestion} />
            <button onclick={() => onSelect(suggestion.ids)}>Usa questa combinazione</button>
          </li>
        {/each}
      </ol>
      {#if !response.results.length}<p>Nessuna combinazione raggiunge le soglie medie con i dati disponibili. Puoi usare il compositore manuale.</p>{/if}
    {:catch error}{@render failure('Ricerca non completata. Riprova con «Mostra combinazioni suggerite».',error)}{/await}
  {/if}
</section>
<style>
  section { border-block-start: 1px solid var(--color-border); margin-block-start: var(--space-4); padding-block-start: var(--space-4); }
  h4 { margin-block: 0 var(--space-3); }
  p { font-size: var(--text-small); overflow-wrap: anywhere; }
  li { border-block-end: 1px solid var(--color-border); padding-block: var(--space-3); }
  h5 { overflow-wrap: anywhere; font-size: var(--text-small); }
  button { max-width: 100%; white-space: normal; }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
