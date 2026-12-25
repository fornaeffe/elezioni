<script lang="ts">
  import type { Snippet } from 'svelte';

  let { children }: { children: Snippet } = $props();
</script>

<div class="filters">
  {@render children()}
</div>

<style>
  .filters {
    display: flex;
    flex-wrap: wrap;
    align-items: end;
    gap: var(--space-4);
    margin-block: var(--space-4);
    min-inline-size: 0;
  }
  .filters > :global(label) {
    display: grid;
    gap: var(--space-2);
    min-inline-size: 0;
    max-inline-size: 100%;
  }
  .filters > :global(label > select) {
    inline-size: 100%;
    min-inline-size: 0;
  }
</style>
