<script lang="ts">
  import type { StatisticsOverview } from '../results/statistics';
  import type { PoliticsScenario } from './scenario/schema';
  import ResultFilters from '../results/ResultFilters.svelte';
  import ResultSection from '../results/ResultSection.svelte';
  import ParliamentChart from '../results/ParliamentChart.svelte';
  import { parliamentGroups } from './parliament';

  let { overview, isReform, lists }: { overview: StatisticsOverview; isReform: boolean; lists: PoliticsScenario['subjects']['lists'] } = $props();
  let kind = $state<'list' | 'subject'>('list');
  let chamber = $state<'camera' | 'senato'>('camera');
  const groups = $derived(parliamentGroups(overview, chamber, kind, isReform, lists));
</script>

<ResultSection title="Parlamento" open>
  <p>Eletti medi sulle {overview.requested} simulazioni richieste; Estero escluso. ≥ indica una media minima quando alcuni esiti non sono disponibili.</p>
  {#if !isReform}
    <p>Rosatellum: nella vista per lista, gli eletti uninominali sono rappresentati separatamente con il colore della coalizione o della lista che li sostiene, senza attribuirli a una lista della coalizione.</p>
  {/if}
  <ResultFilters>
    <label>Raggruppamento
      <select bind:value={kind}>
        <option value="list">Liste</option>
        <option value="subject">Coalizioni / liste singole</option>
      </select>
    </label>
    <label>Ramo
      <select bind:value={chamber}>
        <option value="camera">Camera</option>
        <option value="senato">Senato</option>
      </select>
    </label>
  </ResultFilters>
  {#if groups.length}
    <ParliamentChart {groups} chamber={chamber === 'camera' ? 'Camera' : 'Senato'} />
  {:else}<p role="status">Nessun eletto disponibile per questo ramo.</p>{/if}
</ResultSection>

<style>
  p { font-size: var(--text-small); line-height: 1.5; color: var(--color-text-muted); }
</style>
