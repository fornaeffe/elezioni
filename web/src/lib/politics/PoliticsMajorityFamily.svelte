<script lang="ts">
  import type { MajorityCatalogue } from './majority';
  import { proposalKey, type MajorityFamily } from './majority-search';
  import PoliticsMajorityProposal from './PoliticsMajorityProposal.svelte';
  let { family, catalogue, onSelect }: {
    family: MajorityFamily; catalogue: MajorityCatalogue; onSelect: (ids: readonly string[]) => void;
  } = $props();
  let open = $state(false), shown = $state(10);
  let sharedOpen = $state(false), sharedShown = $state(10);
  const name = (id: string) => catalogue.units.find(u => u.id === id)!.name;
</script>

<li>
  <PoliticsMajorityProposal proposal={family.root} {catalogue} {onSelect} />
  {#if family.extensions.length}
    <details bind:open>
      <summary>Rinforzi utili ({family.extensions.length})</summary>
      {#if open}
        {#each family.extensions.slice(0, shown) as extension (proposalKey(extension.result.ids))}
          <PoliticsMajorityProposal proposal={extension} base={family.root} {catalogue} {onSelect} />
        {/each}
        {#if shown < family.extensions.length}
          <button onclick={() => shown += 10}>Mostra altri rinforzi ({family.extensions.length - shown})</button>
        {/if}
      {/if}
    </details>
  {/if}
  {#if family.shared.length}
    <details bind:open={sharedOpen}>
      <summary>Rinforzi condivisi ({family.shared.length})</summary>
      {#if sharedOpen}
        {#each family.shared.slice(0, sharedShown) as shared (proposalKey(shared.proposal.result.ids))}
          <p><a href={`#majority-${encodeURIComponent(proposalKey(shared.owner.result.ids))}`}>Rinforzo condiviso: {shared.proposal.result.ids.map(name).join(' + ')}</a> (nei dettagli di {shared.owner.result.ids.map(name).join(' + ')}).</p>
        {/each}
        {#if sharedShown < family.shared.length}
          <button onclick={() => sharedShown += 10}>Mostra altri rinforzi condivisi ({family.shared.length - sharedShown})</button>
        {/if}
      {/if}
    </details>
  {/if}
</li>

<style>
  li { border-block-end: 1px solid var(--color-border); padding-block-end: var(--space-3); }
  p { font-size: var(--text-small); overflow-wrap: anywhere; }
  button { max-width: 100%; white-space: normal; }
</style>
