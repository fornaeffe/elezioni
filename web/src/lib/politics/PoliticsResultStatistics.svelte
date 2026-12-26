<script lang="ts">
  import { onMount } from 'svelte';
  import type { ResultServiceClient } from '../core/result-service-client';
  import type { StatisticsOverview } from '../results/statistics';
  import type { BonusPairProbability } from './reform-2026/stored-probabilities';
  import type { ReformSeatEndowments } from './reform-2026/stored-statistics';
  import { probabilityLabel } from './reform-2026/election-probability';
  import ResultSection from '../results/ResultSection.svelte';
  import PoliticsMeanResults from './PoliticsMeanResults.svelte';
  import PoliticsParliament from './PoliticsParliament.svelte';
  import PoliticsMajorityComposer from './PoliticsMajorityComposer.svelte';
  import type { PoliticsScenario } from './scenario/schema';
  import PoliticsSummaryTable from './PoliticsSummaryTable.svelte';
  import PoliticsVoteBoxplots from './PoliticsVoteBoxplots.svelte';
  import PoliticsSeriesSection from './PoliticsSeriesSection.svelte';
  import ReformElectionProbabilitySection from './reform-2026/ReformElectionProbabilitySection.svelte';
  import ReformTerritorialSpinogram from './reform-2026/ReformTerritorialSpinogram.svelte';

  let {
    client,
    resultId,
    owner,
    scrutinyId,
    lists,
  }: {
    client: ResultServiceClient;
    resultId: string;
    owner: string;
    scrutinyId: string;
    lists: PoliticsScenario['subjects']['lists'];
  } = $props();
  const isReform = $derived(scrutinyId === 'politiche-reform-2026-v1');
  let overview = $state.raw<StatisticsOverview | null>(null);
  let endowments = $state.raw<ReformSeatEndowments | null>(null);
  let bonus = $state.raw<BonusPairProbability[] | null>(null);
  let error = $state(''),
    bonusError = $state(''),
    endowmentsError = $state('');

  onMount(() => {
    let alive = true;
    async function load() {
      try {
        const value = await client.call<StatisticsOverview>('statistics', { resultId, owner });
        if (!alive) return;
        overview = value;
        // Both sections depend on the overview cache, but not on each other.
        void loadEndowments();
        if (isReform) void loadBonus();
      } catch (e) {
        if (alive) error = String(e);
      }
    }
    async function loadEndowments() {
      try {
        const seats = await client.call<ReformSeatEndowments>('statistics-endowments', { resultId, owner });
        if (alive) endowments = seats;
      } catch (e) {
        if (alive) endowmentsError = String(e);
      }
    }
    async function loadBonus() {
      try {
        const winners = await client.call<BonusPairProbability[]>('statistics-bonus', { resultId, owner });
        if (alive) bonus = winners;
      } catch (e) {
        if (alive) bonusError = String(e);
      }
    }
    void load();
    return () => {
      alive = false;
    };
  });
</script>

<div class="reform-statistics" aria-label="Statistiche riforma">
  {#if error}<p role="alert">{error}</p>{/if}
  {#if overview}
    {@const o = overview}
    {#if isReform}<ResultSection title="Vincitori del premio" open>
        <p>
          Percentuale delle simulazioni richieste in cui il premio congiunto è 
          assegnato alla coppia collegata
          Camera–Senato, indipendentemente dai seggi poi coperti. Nel caso siano presenti 
          simulazioni dove non è stato possibile completare lo scrutinio, ≥ 
          indica la percentuale minima.
        </p>
        {#if bonusError}<p role="alert">Impossibile caricare i vincitori del premio: {bonusError}</p>
        {:else if bonus === null}<p role="status">Caricamento dei vincitori del premio…</p>
        {:else}<div class="bonus-bars">
            {#each bonus as row (row.id)}<div class="bonus-row">
                <span>{row.name}</span>
                <span class="bonus-track">
                  <span
                    style:width={`${(100 * row.wins) / o.requested}%`}
                    style:background={row.color}
                  ></span>
                </span>
                <strong>{probabilityLabel(row, o.requested)}</strong>
              </div>{:else}<p>Nessuna assegnazione del premio disponibile.</p>{/each}
          </div>{/if}
      </ResultSection>{/if}
    <PoliticsParliament {overview} {isReform} {lists} />
    <PoliticsMajorityComposer {client} {resultId} {owner} />
    <PoliticsMeanResults {overview} {isReform} />
    {#if endowmentsError || endowments === null || endowments.colleges.length || endowments.bonusSlates.length}
      <ResultSection title="Dotazioni dei seggi per collegio e liste del premio">
        {#if endowmentsError}<p role="alert">Impossibile caricare le dotazioni dei seggi: {endowmentsError}</p>
        {:else if endowments === null}<p role="status">Caricamento delle dotazioni dei seggi…</p>
        {:else}
          {#if endowments.colleges.length}
            <h4>Seggi per collegio</h4>
            <div class="table-scroll">
              <table>
                <caption>Dotazione di ogni collegio, con e senza premio</caption>
                <thead>
                  <tr>
                    <th>Ramo</th>
                    <th>Circoscrizione</th>
                    <th>Collegio</th>
                    <th>Tipo</th>
                    <th>Senza premio</th>
                    <th>Con premio</th>
                  </tr>
                </thead>
                <tbody>
                  {#each endowments.colleges as row (`${row.chamber}:${row.college}`)}
                    <tr>
                      <td>{row.chamber === 'camera' ? 'Camera' : 'Senato'}</td>
                      <td>{row.territoryName}</td>
                      <td>{row.collegeName}</td>
                      <td>{row.kind}</td>
                      <td>{row.seatsWithoutBonus}</td>
                      <td>{row.seatsWithBonus}</td>
                    </tr>
                  {/each}
                </tbody>
              </table>
            </div>
          {/if}
          {#if endowments.bonusSlates.length}
            <h4>Seggi delle liste del premio</h4>
            <div class="table-scroll">
              <table>
                <caption>Dotazione della lista del premio per circoscrizione</caption>
                <thead>
                  <tr>
                    <th>Ramo</th>
                    <th>Circoscrizione</th>
                    <th>Seggi della lista del premio</th>
                  </tr>
                </thead>
                <tbody>
                  {#each endowments.bonusSlates as row (`${row.chamber}:${row.territory}`)}
                    <tr>
                      <td>{row.chamber === 'camera' ? 'Camera' : 'Senato'}</td>
                      <td>{row.territoryName}</td>
                      <td>{row.seats}</td>
                    </tr>
                  {/each}
                </tbody>
              </table>
            </div>
          {/if}
        {/if}
      </ResultSection>
    {/if}
    <PoliticsSummaryTable {overview} {isReform} />
    <PoliticsVoteBoxplots {client} {resultId} {owner} {overview} />
    {#if isReform}<ReformElectionProbabilitySection
        {client}
        {resultId}
        {owner}
        series={overview.series}
      />{/if}
    <PoliticsSeriesSection {client} {resultId} {owner} series={overview.series} variant="scatter" />
    <PoliticsSeriesSection {client} {resultId} {owner} series={overview.series} variant="spine" />
    {#if isReform}<ReformTerritorialSpinogram {client} {resultId} {owner} {overview} />{/if}
  {:else if !error}<p role="status">Preparazione delle statistiche…</p>{/if}
</div>

<style>
  .reform-statistics {
    margin: 1.5rem 0;
  }
  p {
    font-size: 0.85rem;
    line-height: 1.5;
    color: var(--color-text-muted);
  }
  .bonus-bars {
    display: grid;
    gap: 0.6rem;
    margin: 1rem 0;
    font-size: 0.85rem;
  }
  .bonus-row {
    display: grid;
    grid-template-columns: minmax(5rem, 1fr) 2fr 5rem;
    gap: 0.5rem;
    align-items: center;
  }
  .bonus-track {
    background: var(--color-track);
    height: 0.75rem;
    border-radius: 1rem;
    overflow: hidden;
  }
  .bonus-track > span {
    display: block;
    height: 100%;
  }
  .table-scroll {
    overflow: auto;
  }
  table {
    border-collapse: collapse;
    font-size: 0.8rem;
  }
  th,
  td {
    padding: 0.5rem;
    border-bottom: 1px solid var(--color-border);
    text-align: left;
  }
</style>
