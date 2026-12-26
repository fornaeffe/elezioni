<script lang="ts">
  import type { MajorityCatalogue, MajorityProbability } from './majority';
  import { majorityProbability } from './majority';
  import { majorityProbabilityGain, proposalKey, type MajorityProposal } from './majority-search';
  import PoliticsMajorityValues from './PoliticsMajorityValues.svelte';
  let { proposal, catalogue, base, onSelect }: {
    proposal: MajorityProposal; catalogue: MajorityCatalogue; base?: MajorityProposal;
    onSelect: (ids: readonly string[]) => void;
  } = $props();
  let rolesOpen = $state(false);
  const name = (id: string) => catalogue.units.find(u => u.id === id)!.name;
  const percent = (value: number) => (100 * value).toLocaleString('it-IT', { maximumFractionDigits: 1 });
  const outcome = (p: MajorityProposal) => p.result.joint ?? p.result.chambers[0];
  function gain(previous: MajorityProbability) {
    const { lower, upper } = majorityProbabilityGain(outcome(proposal), previous, catalogue.requested);
    return lower === upper ? `${percent(lower)} punti percentuali` : `tra ${percent(lower)} e ${percent(upper)} punti percentuali`;
  }
</script>

<article id={`majority-${encodeURIComponent(proposalKey(proposal.result.ids))}`} aria-label={proposal.result.ids.map(name).join(' + ')}>
  <h5>{proposal.result.ids.map(name).join(' + ')}</h5>
  <p>Nucleo minimo nei vincoli scelti per i livelli: {proposal.levels.map(q => `${percent(q)}%`).join(', ')}.</p>
  {#if base}<p>Rinforzo del nucleo: aumento della probabilità di {gain(outcome(base))}.</p>{/if}
  {#if proposal.splitCoalitions.length}
    <p>Coalizioni utilizzate in parte: {proposal.splitCoalitions.map(id => catalogue.coalitions.find(c => c.id === id)!.name).join(', ')}.</p>
  {:else}<p>Nessuna coalizione dello scenario suddivisa.</p>{/if}
  <PoliticsMajorityValues result={proposal.result} />
  <button onclick={() => onSelect(proposal.result.ids)}>Usa questa combinazione</button>
  <details bind:open={rolesOpen}>
    <summary>Ruolo dei membri</summary>
    {#if rolesOpen}
      <p>Probabilità di maggioranza {proposal.result.joint ? 'contemporanea Camera–Senato' : 'nel ramo rinnovato'} eliminando ciascuna componente ammessa dai vincoli:</p>
      <ul>
        {#each proposal.removals as member (proposalKey(member.ids))}
          <li>Senza {member.ids.map(name).join(' + ')}: {majorityProbability(member.probability, catalogue.requested)}; calo di {gain(member.probability)}.</li>
        {/each}
      </ul>
    {/if}
  </details>
</article>

<style>
  article { padding-block: var(--space-3); overflow-wrap: anywhere; }
  h5 { margin-block: 0 var(--space-3); font-size: var(--text-small); }
  p, li { font-size: var(--text-small); }
  button { max-width: 100%; white-space: normal; }
  details { margin-block-start: var(--space-3); }
</style>
