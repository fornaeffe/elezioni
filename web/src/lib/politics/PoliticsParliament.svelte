<script lang="ts">
  import type { StatisticsOverview } from '../results/statistics';
  import type { ResultServiceClient } from '../core/result-service-client';
  import { errorDiagnostic } from '../core/operation-error';
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import type { Chamber } from './scenario/schema';
  import ResultFilters from '../results/ResultFilters.svelte';
  import ResultSection from '../results/ResultSection.svelte';
  import ParliamentChart from '../results/ParliamentChart.svelte';
  import PoliticsMajorityStats from './PoliticsMajorityStats.svelte';
  import PoliticsParliamentSummary from './PoliticsParliamentSummary.svelte';
  import { parliamentGroupLayout, parliamentGroups, parliamentSelection, toggleParliamentGroup } from './parliament';

  let { overview, isReform, client, resultId, owner }: {
    overview: StatisticsOverview; isReform: boolean; client: ResultServiceClient; resultId: string; owner: string;
  } = $props();
  let open = $state(true);
  let kind = $state<'list' | 'subject'>('list');
  let chamber = $state<Chamber>('camera');
  let ids = $state<string[]>([]);
  let simulation = $state<number | undefined>();
  let simulationInvalid = $state(false);
  const uid = $props.id();
  function changeSimulation(event: Event) {
    const input = event.currentTarget as HTMLInputElement;
    simulationInvalid = !input.validity.valid;
    if (!simulationInvalid) simulation = input.value === '' ? undefined : input.valueAsNumber;
  }
  // Both views consume one aggregation; changing the chamber only changes presentation.
  const catalogue = $derived(client.call<MajorityCatalogue>('statistics-majority', { resultId, owner }));
  const view = $derived(simulation === undefined ? catalogue : client.call<MajorityCatalogue>('statistics-majority', { resultId, owner, simulation }));
  const result = $derived(open && ids.length ? client.call<MajorityResult>('statistics-majority', {
    resultId, owner, simulation, majorityUnits: [...ids],
  }) : null);
</script>

<ResultSection title="Parlamento" bind:open>
  {#if simulation === undefined}
    <p>Eletti medi sulle {overview.requested} simulazioni richieste; Estero escluso. ≥ indica una media minima quando alcuni esiti non sono disponibili.</p>
  {:else}
    <p>Eletti della simulazione {simulation}; Estero escluso. ≥ indica gli eletti confermati quando l’esito è incompleto.</p>
  {/if}
  {#if overview.legacy}<p role="note">
    Archivio precedente: alcune affiliazioni non sono ricostruibili; i grafici locali richiedono una nuova
    esecuzione. L’apertura dell’archivio non esegue simulazioni.
  </p>{/if}
  {#if !isReform}
    <p>Rosatellum: le liste autonome includono i propri uninominali. Gli uninominali di coalizione sono rappresentati separatamente con il colore della coalizione, senza attribuirli alle liste aderenti.</p>
  {:else}
    <p>Il raggruppamento per coalizione riunisce le affiliazioni finali delle liste aderenti. Gli eletti senza affiliazione dichiarata restano separati.</p>
  {/if}

  <p>
    Puoi comporre un gruppo di liste selezionandole dal grafico o dalla legenda,
    {#if simulation === undefined}verrà mostrato il numero di eletti medio e mediano per il gruppo selezionato,
      e la probabilità che il gruppo abbia la maggioranza assoluta.
    {:else}verranno mostrati il numero di eletti e il raggiungimento della maggioranza assoluta nella simulazione selezionata.{/if}
    Nel calcolo della maggioranza Estero e senatori a vita sono esclusi; le
    soglie per la maggioranza restano fisse anche con seggi vacanti.
    {#if simulation === undefined}Le percentuali usano tutte le simulazioni richieste; ≥ indica un minimo confermato.{/if}
  </p>
  {#await catalogue}
    <p role="status">Caricamento delle unità selezionabili…</p>
  {:then c}
  {@const activeChamber = c.chambers.includes(chamber) ? chamber : c.chambers[0] ?? 'camera'}
  <ResultFilters>
    <label>Raggruppamento
      <select bind:value={kind}>
        <option value="list">Liste</option>
        <option value="subject">Coalizioni / liste singole</option>
      </select>
    </label>
    <label>Ramo
      <select value={activeChamber} onchange={event => chamber = event.currentTarget.value as Chamber}>
        {#each c.chambers as ch (ch)}
          <option value={ch}>{ch === 'camera' ? 'Camera' : 'Senato'}</option>
        {/each}
      </select>
    </label>
    <label>Simulazione (vuoto = tutte)
      <input type="number" min="1" max={overview.requested} step="1" value={simulation ?? ''}
        oninput={changeSimulation} aria-invalid={simulationInvalid} aria-describedby={simulationInvalid ? `${uid}-simulation-error` : undefined} />
    </label>
    <button onclick={() => ids = []} disabled={!ids.length}>Svuota selezione</button>
  </ResultFilters>
  {#if simulationInvalid}<p id={`${uid}-simulation-error`} role="alert">Inserisci un numero intero da 1 a {overview.requested}, oppure lascia il campo vuoto.</p>{/if}
  {#if !simulationInvalid}
  {#await view}
    <p role="status">Caricamento del Parlamento…</p>
  {:then current}
    {@const units = parliamentGroups(overview, current, activeChamber, 'list')}
    {@const groups = kind === 'list' ? units : parliamentGroups(overview, current, activeChamber, kind)}
    {@const layout = parliamentGroupLayout(units, groups)}
    {@const selection = new Map(groups.map(g => [g.id, parliamentSelection(g.unitIds, ids)]))}
    {#if groups.length}
      <ParliamentChart {groups} {layout} {selection} single={simulation !== undefined} chamber={activeChamber === 'camera' ? 'Camera' : 'Senato'}
        onToggle={(id) => {
          const group = groups.find(g => g.id === id);
          if (group) ids = toggleParliamentGroup(group.unitIds, ids);
        }}>
        {#snippet center()}
          {#if ids.length}
            <PoliticsParliamentSummary catalogue={current} {ids} chamber={activeChamber} {result} />
          {/if}
        {/snippet}
      </ParliamentChart>
    {:else}<p role="status">Nessun eletto disponibile per questo ramo.</p>{/if}
    <PoliticsMajorityStats {client} {resultId} {owner} catalogue={current} {ids} {result}
      onSelect={(value) => ids = [...value]} />
  {:catch error}
    <p role="alert">Impossibile caricare il Parlamento e il compositore. Riapri la sessione dei risultati.</p>
    <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error, 'RESULT_SERVICE_ERROR'), null, 2)}</pre></details>
  {/await}
  {/if}
  {:catch error}
    <p role="alert">Impossibile caricare le unità selezionabili. Riapri la sessione dei risultati.</p>
    <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error, 'RESULT_SERVICE_ERROR'), null, 2)}</pre></details>
  {/await}
</ResultSection>

<style>
  p { font-size: var(--text-small); line-height: 1.5; color: var(--color-text-muted); }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
