<script lang="ts">
  import { Plus, Trash2 } from '@lucide/svelte';
  import SearchCombobox from '$lib/ui/SearchCombobox.svelte';

  let { members, names, options, minimumMembers = 0, onAdd, onRemove }: {
    members: readonly string[];
    names: ReadonlyMap<string, string>;
    options: readonly { value: string; label: string }[];
    minimumMembers?: number;
    onAdd: (id: string) => boolean;
    onRemove: (id: string) => void;
  } = $props();

  const addLabel = 'Aggiungi componente al raggruppamento';
  let selection = $state('');
  let available = $derived(options.filter(option => !members.includes(option.value)));
  let selected = $derived(available.find(option => option.value === selection));
  let removalDisabled = $derived(members.length <= minimumMembers);

  function add() {
    if (selected && onAdd(selected.value)) selection = '';
  }
</script>

<div class="pool-members">
  {#if members.length}
    <ul>
      {#each members as id (id)}
        {@const removeLabel = `Rimuovi ${names.get(id) ?? id} dal raggruppamento`}
        <li>
          <span>{names.get(id) ?? id}</span>
          <button class="remove-component" type="button" data-variant="danger" aria-label={removeLabel}
            title={removalDisabled ? `Il raggruppamento deve conservare almeno ${minimumMembers} componenti` : removeLabel}
            disabled={removalDisabled} onclick={() => onRemove(id)}><Trash2 size={16} aria-hidden="true" /></button>
        </li>
      {/each}
    </ul>
  {/if}
  <div class="pool-add-row">
    <SearchCombobox label={addLabel} value={selected?.value ?? ''} options={available} onValueChange={id => selection = id} />
    <button type="button" aria-label={addLabel} title={addLabel} disabled={!selected} onclick={add}><Plus size={16} aria-hidden="true" /></button>
  </div>
</div>

<style>
  .pool-members, ul { display: grid; gap: var(--space-1); }
  .pool-members { max-inline-size: 38rem; }
  ul { margin: 0; padding: 0; list-style: none; }
  li { display: grid; grid-template-columns: minmax(0, 1fr) 1.75rem; align-items: center; gap: var(--space-2); padding-inline: var(--space-2); border-radius: var(--radius-control); transition: background-color 120ms ease; }
  li:hover, li:focus-within { background: var(--color-background-hover); }
  .pool-add-row { display: flex; align-items: end; gap: var(--space-1); margin-block-end: var(--space-2); }
  .pool-add-row :global([data-field]) { flex: 1; min-inline-size: 0; }
  .remove-component { inline-size: 1.75rem; block-size: 1.75rem; justify-content: center; padding: 0; }
</style>
