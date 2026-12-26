<script lang="ts">
  import { onDestroy } from 'svelte';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import { errorDiagnostic } from '../core/operation-error';
  import ResultSection from '../results/ResultSection.svelte';
  import PoliticsMajorityValues from './PoliticsMajorityValues.svelte';
  let { client, resultId, owner }: { client: ResultServiceClient; resultId: string; owner: string } = $props();
  let open = $state(false), started = $state(false);
  let ids = $state<string[]>([]);
  let cancelJob: (() => void) | undefined;
  let suggestions = $state<Promise<{ catalogue: MajorityCatalogue; results: MajorityResult[]; conservative: boolean }> | null>(null);
  const catalogue = $derived(started ? client.call<MajorityCatalogue>('statistics-majority',{resultId,owner}) : null);
  const result = $derived(open && ids.length ? client.call<MajorityResult>('statistics-majority',{resultId,owner,majorityUnits:[...ids]}) : null);
  function toggle(value: boolean) { if(value) started=true; }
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
  function toggleCoalition(c: MajorityCatalogue, coalition: string) {
    const members=c.units.filter(u=>u.coalition===coalition).map(u=>u.id);
    ids=members.every(id=>ids.includes(id)) ? ids.filter(id=>!members.includes(id)) : [...new Set([...ids,...members])];
  }
  onDestroy(cancel);
</script>

{#snippet failure(message: string, error: unknown)}
  <p role="alert">{message}</p>
  <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error,'RESULT_SERVICE_ERROR'),null,2)}</pre></details>
{/snippet}

<ResultSection title="Compositore di maggioranze" bind:open onToggle={toggle}>
  <p>Componi un gruppo di eletti. Estero e senatori a vita sono esclusi; le soglie restano fisse anche con seggi vacanti.
    Le percentuali usano tutte le simulazioni richieste; ≥ indica un minimo confermato.</p>
  {#if catalogue}
    {#await catalogue}<p role="status">Caricamento delle unità selezionabili…</p>
    {:then c}
      <fieldset>
        <legend>Unità della maggioranza</legend>
        {#each c.units as unit (unit.id)}
          <label><input type="checkbox" bind:group={ids} value={unit.id} /> {unit.name}</label>
        {/each}
      </fieldset>
      <div class="actions">
        {#each c.coalitions as coalition (coalition.id)}
          <button onclick={()=>toggleCoalition(c,coalition.id)} aria-pressed={c.units.filter(u=>u.coalition===coalition.id).every(u=>ids.includes(u.id))}>{coalition.name}: seleziona/deseleziona coalizione</button>
        {/each}
        <button onclick={()=>ids=[]}>Svuota selezione</button>
      </div>
      <p>Le liste non coalizzate includono i propri uninominali. Gli uninominali di coalizione sono una voce separata, non attribuita alle liste aderenti.</p>
      {#if result}
        {#await result}<p role="status">Aggiornamento della maggioranza…</p>
        {:then value}<PoliticsMajorityValues result={value} />
        {:catch error}{@render failure('Impossibile calcolare la maggioranza. Riprova modificando la selezione.',error)}{/await}
      {:else}<p>Seleziona almeno una voce per calcolare la maggioranza.</p>{/if}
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
                <h4>{suggestion.ids.map(id=>c.units.find(u=>u.id===id)!.name).join(' + ')}</h4>
                <PoliticsMajorityValues result={suggestion} />
                <button onclick={()=>ids=[...suggestion.ids]}>Usa questa combinazione</button>
              </li>
            {/each}
          </ol>
          {#if !response.results.length}<p>Nessuna combinazione raggiunge le soglie medie con i dati disponibili. Puoi usare il compositore manuale.</p>{/if}
        {:catch error}{@render failure('Ricerca non completata. Riprova con «Mostra combinazioni suggerite».',error)}{/await}
      {/if}
    {:catch error}{@render failure('Impossibile caricare il compositore. Riapri la sessione dei risultati.',error)}{/await}
  {/if}
</ResultSection>
<style>
  fieldset { display: grid; gap: var(--space-2); min-width: 0; }
  label { display: flex; align-items: baseline; gap: var(--space-2); overflow-wrap: anywhere; }
  .actions { display: flex; flex-wrap: wrap; gap: var(--space-2); margin-block: var(--space-3); }
  p { font-size: var(--text-small); }
  li { border-block-end: 1px solid var(--color-border); padding-block: var(--space-3); }
  h4 { overflow-wrap: anywhere; }
  button { max-width: 100%; white-space: normal; }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
