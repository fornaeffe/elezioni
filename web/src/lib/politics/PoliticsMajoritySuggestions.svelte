<script lang="ts">
  import { onDestroy } from 'svelte';
  import { SvelteMap } from 'svelte/reactivity';
  import type { ResultServiceClient } from '../core/result-service-client';
  import { errorDiagnostic } from '../core/operation-error';
  import type { MajorityCatalogue } from './majority';
  import { majorityFamilies, parseMajorityLevels, proposalKey, type MajorityProposal } from './majority-search';
  import PoliticsMajorityFamily from './PoliticsMajorityFamily.svelte';
  let { client, resultId, owner, catalogue, onSelect }: {
    client: ResultServiceClient; resultId: string; owner: string; catalogue: MajorityCatalogue;
    onSelect: (ids: readonly string[]) => void;
  } = $props();
  const uid = $props.id();
  const single = $derived(catalogue.simulation !== undefined);
  let levelText = $state('50; 80; 95');
  let respectCoalitions = $state(true);
  const parsed = $derived.by(() => {
    if (single) return { levels: [1], error: '' };
    try { return { levels: parseMajorityLevels(levelText), error: '' }; }
    catch { return { levels: [], error: 'Inserisci percentuali maggiori di 0 e fino a 100, separate da punto e virgola.' }; }
  });
  // Proposals are immutable snapshots. Keep collection reactivity without
  // wrapping thousands of nested result objects in deep state proxies.
  const proposals = new SvelteMap<string, MajorityProposal>();
  let status = $state<'idle' | 'loading' | 'searching' | 'stopping' | 'complete' | 'interrupted' | 'failed'>('idle');
  let evaluated = $state(0), uncertain = $state(false), failure = $state<unknown>(null);
  let shown = $state(10);
  const families = $derived(majorityFamilies([...proposals.values()]));
  const running = $derived(status === 'loading' || status === 'searching' || status === 'stopping');
  let active: { cancel: () => void } | undefined;
  function dispose() {
    const previous = active;
    active = undefined;
    previous?.cancel();
  }
  function search() {
    if (parsed.error) return;
    dispose();
    // Capture the original session/client: parent teardown may already expose a replacement.
    const request = { resultId, owner, simulation: catalogue.simulation, majorityJob: crypto.randomUUID(), majorityLevels: [...parsed.levels], majorityRespectCoalitions: respectCoalitions };
    const jobClient = client;
    const job = { cancel: () => { void jobClient.call('statistics-majority-cancel', request).catch(() => {}); } };
    active = job;
    proposals.clear(); evaluated = 0; shown = 10; uncertain = false; failure = null; status = 'loading';
    void jobClient.searchMajorities(request, update => {
      if (active !== job) return;
      for (const proposal of update.proposals) proposals.set(proposalKey(proposal.result.ids), proposal);
      evaluated = update.evaluated;
      if (status !== 'stopping') status = update.phase;
    }).then(response => {
      if (active !== job) return;
      // The terminal response repeats the streamed immutable proposals. Preserve
      // their identities, adding only proposals not already received.
      for (const proposal of response.proposals) {
        const key = proposalKey(proposal.result.ids);
        if (!proposals.has(key)) proposals.set(key, proposal);
      }
      evaluated = response.evaluated; uncertain = response.uncertain;
      status = response.status;
      active = undefined;
    }).catch(error => {
      if (active !== job) return;
      failure = error; status = 'failed'; active = undefined;
    });
  }
  function stop() {
    if (!active || status === 'stopping') return;
    status = 'stopping'; active.cancel();
  }
  onDestroy(dispose);
</script>

<div class="suggestions">
  <h4>Cerca possibili maggioranze</h4>
  <label class="coalitions"><input type="checkbox" bind:checked={respectCoalitions} disabled={running} aria-describedby={`${uid}-coalitions-help`} /> Mantieni intere le coalizioni negli accordi con altri soggetti</label>
  <p id={`${uid}-coalitions-help`}>Sono ammessi sottoinsiemi di una sola coalizione. Per unirli ad altri soggetti occorre includere tutta la coalizione; disattiva il vincolo per esplorare anche ricomposizioni parziali.</p>
  {#if !single}<details>
    <summary>Livelli di probabilità</summary>
    <label for={`${uid}-levels`}>Livelli di probabilità (%)</label>
    <input id={`${uid}-levels`} bind:value={levelText} disabled={running} aria-invalid={Boolean(parsed.error)} aria-describedby={`${uid}-help${parsed.error ? ` ${uid}-error` : ''}`} />
    <p id={`${uid}-help`}>Separa i livelli con «;», ad esempio 50; 80; 95. Ogni nucleo deve raggiungere il livello e perderlo togliendo una componente ammessa dai vincoli: negli accordi misti, una coalizione intera oppure un soggetto autonomo.</p>
    {#if parsed.error}<p id={`${uid}-error`} role="alert">{parsed.error}</p>{/if}
  </details>{:else}
    <p>La ricerca trova i nuclei minimi che raggiungono la maggioranza {catalogue.chambers.length === 2 ? 'contemporaneamente alla Camera e al Senato' : 'nel ramo rinnovato'} nella simulazione {catalogue.simulation}.</p>
  {/if}
  <button onclick={search} disabled={running || Boolean(parsed.error)}>Mostra combinazioni suggerite</button>
  {#if running}<button onclick={stop} disabled={status === 'stopping'}>Interrompi ricerca</button>{/if}
  {#if status !== 'idle'}
    <p role="status" aria-atomic="true">
      {#if status === 'loading'}Lettura dei risultati per la ricerca…
      {:else if status === 'searching'}Ricerca in corso: le proposte sono verificate, l’elenco è ancora incompleto.
      {:else if status === 'stopping'}Interruzione della ricerca…
      {:else if status === 'interrupted'}Ricerca interrotta: altre combinazioni potrebbero esistere.
      {:else if status === 'complete'}Ricerca completata sui dati disponibili.
      {:else}Ricerca non completata. Le proposte già verificate restano disponibili.{/if}
      {proposals.size.toLocaleString('it-IT')} nuclei trovati · {evaluated.toLocaleString('it-IT')} valutazioni.
    </p>
    {#if uncertain}<p>Esiti incompleti: sono mostrati solo nuclei la cui {single ? 'maggioranza' : 'probabilità'} e minimalità sono dimostrate dai dati disponibili. Altre combinazioni potrebbero non essere certificabili.</p>{/if}
    {#if failure}
      <p role="alert">Ricerca non completata. Riprova con «Mostra combinazioni suggerite».</p>
      <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(failure, 'RESULT_SERVICE_ERROR'), null, 2)}</pre></details>
    {/if}
    <ol aria-label="Famiglie di maggioranze">
      {#each families.slice(0, shown) as family (proposalKey(family.root.result.ids))}
        <PoliticsMajorityFamily {family} {catalogue} {onSelect} />
      {/each}
    </ol>
    {#if shown < families.length}
      <p>Visualizzate {shown} di {families.length} famiglie trovate.</p>
      <button onclick={() => shown += 10}>Mostra altre famiglie ({families.length - shown})</button>
    {/if}
    {#if status === 'complete' && !proposals.size}<p>{single ? 'Nessuna combinazione raggiunge la maggioranza con minimalità verificabile. Puoi usare il compositore manuale.' : 'Nessuna combinazione raggiunge i livelli scelti con minimalità verificabile. Puoi cambiare i livelli o usare il compositore manuale.'}</p>{/if}
  {/if}
</div>

<style>
  .suggestions { margin-block-start: var(--space-3); }
  label { display: block; }
  .coalitions { display: flex; align-items: baseline; gap: var(--space-2); }
  input { max-width: 100%; }
  button { max-width: 100%; white-space: normal; margin-block-start: var(--space-3); }
  p { font-size: var(--text-small); overflow-wrap: anywhere; }
  ol { padding-inline-start: var(--space-4); }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
