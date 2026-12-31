<script lang="ts">
  import type { Snippet } from 'svelte';
  let { label, children }: { label: string; children: Snippet } = $props();
</script>
<!-- svelte-ignore a11y_no_noninteractive_tabindex (Keyboard users need a focus target for native horizontal scrolling.) -->
<div class="scroll-region" role="region" aria-label={label} tabindex="0">{@render children()}</div>
<style>
  .scroll-region { overflow-x: auto; min-width: 0; margin-block: var(--space-4); }
</style>
