<script lang="ts">
  import type { ResultServiceClient } from '../core/result-service-client';
  import { errorDiagnostic } from '../core/operation-error';
  import ResultSection from '../results/ResultSection.svelte';
  import SearchCombobox from '../ui/SearchCombobox.svelte';
  import { candidateProbabilityLabel, slotKey, type CandidateResults, type CandidateSlot, type FixedCandidate } from './candidate-results';
  import { REFORM, type PoliticsScenario } from './scenario/schema';

  let { client, resultId, owner, scenario }: {
    client: ResultServiceClient; resultId: string; owner: string; scenario: PoliticsScenario;
  } = $props();
  let open = $state(false);
  let selectedId = $state('');
  const catalogue = $derived(client.call<FixedCandidate[]>('statistics-candidate-catalogue', { resultId, owner }));
  const results = $derived(open ? client.call<CandidateResults>('statistics-candidates', { resultId, owner }) : null);
  const roles: Record<CandidateSlot['role'], string> = {
    ordinary: 'Ordinario', bonus: 'Premio', special: 'Uninominale speciale', uninominal: 'Uninominale', plurinominal: 'Plurinominale'
  };
  function subject(slot: CandidateSlot): string {
    return (slot.owner.kind === 'list' ? scenario.subjects.lists : scenario.subjects.coalitions).find(s => s.id === slot.owner.id)?.name ?? slot.owner.id;
  }
  function options(candidates: readonly FixedCandidate[]) {
    return candidates.map(c => {
      const person = scenario.candidates.find(p => p.id === c.id);
      const birthDate = person && candidates.some(other => other.id !== c.id && other.name === c.name) ?
        person.birthDate.split('-').reverse().join('/') : '';
      return { value: c.id, label: c.name, detail: [birthDate,
        [...new Set(c.slots.map(s => `${s.chamber === 'camera' ? 'Camera' : 'Senato'} · ${subject(s)}`))].join('; ')].filter(Boolean).join(' · ') };
    });
  }
</script>

{#await catalogue then candidates}
  {#if candidates.length}
    <ResultSection title="Risultati per candidato" bind:open>
      {#if open}
        {#await results}
          <p role="status">Calcolo delle probabilità dei candidati…</p>
        {:then data}
          {#if data}
            {@const selected = data.candidates.find(c => c.id === selectedId) ?? data.candidates[0]}
            {#if selected}
              {#if candidates.length > 1}
                <SearchCombobox label="Candidato" value={selected.id} options={options(candidates)} onValueChange={value => selectedId = value} />
              {/if}
              <h3>{selected.name}</h3>
              {#if !data.available}
                <p role="status">Questo risultato non conserva gli esiti individuali. Per ottenere le probabilità occorre avviare una nuova simulazione.</p>
              {:else}
                <p class="overall">Probabilità complessiva di elezione: <strong>{candidateProbabilityLabel(selected.overall, data.requested)}</strong></p>
                <p role="status">Eletto in {selected.overall.wins} simulazioni su {data.requested} richieste.
                  Esiti sconosciuti: {data.requested - selected.overall.known}.</p>
                <div class="table-scroll">
                  <table>
                    <caption>Probabilità per candidatura di {selected.name}</caption>
                    <thead><tr><th>Camera</th><th>Candidatura</th><th>Lista / coalizione</th><th>Posizione</th><th>Probabilità</th></tr></thead>
                    <tbody>
                      {#each selected.slotResults as entry (slotKey(entry.slot))}
                        {@const slot = entry.slot}
                        <tr>
                          <td>{slot.chamber === 'camera' ? 'Camera' : 'Senato'}</td>
                          <td>{slot.locationName} · {roles[slot.role]}
                            {#if !selected.slots.some(s => slotKey(s) === slotKey(slot))}<small>Candidatura generata</small>{/if}
                          </td>
                          <td>{subject(slot)}
                            {#if slot.owner.kind === 'coalition' && slot.affiliationListId}
                              <small>{scenario.subjects.lists.find(l => l.id === slot.affiliationListId)?.name ?? slot.affiliationListId}</small>
                            {/if}
                          </td>
                          <td>{slot.position ?? 'n.d.'}</td>
                          <td>{candidateProbabilityLabel(entry.counts, data.requested)}
                            <small>{entry.counts.wins} su {data.requested}; {data.requested - entry.counts.known} sconosciuti</small>
                          </td>
                        </tr>
                      {/each}
                    </tbody>
                  </table>
                </div>
                <p>Le probabilità per candidatura riguardano il seggio finale, dopo opzioni e recuperi, sul totale delle simulazioni richieste.
                  La probabilità complessiva conta ciascuna simulazione una sola volta.
                  Gli intervalli indicano il minimo e il massimo compatibili con gli esiti sconosciuti; «n.d.» indica assenza di esiti determinati.</p>
                {#if data.legacy}<p>Archivio precedente: il dettaglio è disponibile per gli slot fissati; le eventuali candidature aggiuntive generate non sono conservate.</p>{/if}
                {#if scenario.selection.scrutiny.id === REFORM}<p>Le probabilità individuali sono condizionate al modello delle preferenze e alle ipotesi selezionate; non sono previsioni individuali calibrate.</p>{/if}
              {/if}
            {/if}
          {/if}
        {:catch error}
          <p role="alert">Impossibile calcolare i risultati dei candidati. Chiudi e riapri la sezione per riprovare.</p>
          <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error, 'RESULT_SERVICE_ERROR'), null, 2)}</pre></details>
        {/await}
      {/if}
    </ResultSection>
  {/if}
{:catch error}
  <p role="alert">Impossibile leggere l’elenco dei candidati fissati. Riapri il risultato per riprovare.</p>
  <details><summary>Dettagli dell’errore</summary><pre>{JSON.stringify(errorDiagnostic(error, 'RESULT_SERVICE_ERROR'), null, 2)}</pre></details>
{/await}

<style>
  h3 { margin-block: var(--space-4) var(--space-2); }
  .overall { font-size: 1.125rem; }
  p, small { color: var(--color-text-muted); }
  small { display: block; font-size: var(--text-small); }
  .table-scroll { overflow-x: auto; }
  table { inline-size: 100%; border-collapse: collapse; font-size: var(--text-small); }
  caption { text-align: start; padding-block: var(--space-2); }
  th, td { padding: var(--space-2); border-block-end: 1px solid var(--color-border); text-align: start; vertical-align: top; }
  th:last-child, td:last-child { text-align: end; }
  pre { white-space: pre-wrap; overflow-wrap: anywhere; }
</style>
