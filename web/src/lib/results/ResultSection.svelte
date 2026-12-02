<script lang="ts">
  import type { Snippet } from 'svelte';
  type Severity = 'error' | 'warning' | 'info';
  type SeverityBadge = { severity: Severity; count: number };

  let {
    title,
    open = $bindable(false),
    compact = false,
    badges = [],
    children,
    onToggle,
  }: {
    title: string;
    open?: boolean;
    compact?: boolean;
    badges?: SeverityBadge[];
    children: Snippet<[boolean]>;
    onToggle?: (open: boolean) => void;
  } = $props();
  const orderedBadges = $derived([...badges].sort((a, b) => {
    const rank = { error: 0, warning: 1, info: 2 };
    return rank[a.severity] - rank[b.severity];
  }));
  const visibleBadges = $derived(orderedBadges.filter((badge) => badge.count > 0));
</script>

<details
  class={{ compact }}
  bind:open
  ontoggle={(event) => onToggle?.(event.currentTarget.open)}
  role={compact ? undefined : 'region'}
  aria-label={title}
>
  <summary>
    <span>{title}</span>
    {#if visibleBadges.length}<span class="badges">
        {#each visibleBadges as badge (badge.severity)}
          <span class={['badge', { info: badge.severity === 'info', warning: badge.severity === 'warning', error: badge.severity === 'error' }]} aria-label={`${badge.count} ${badge.severity === 'error' ? 'errori' : badge.severity === 'warning' ? 'avvisi' : 'informazioni'}`}>
            {badge.count}
          </span>
        {/each}
      </span>{/if}
  </summary>
  {@render children(open)}
</details>

<style>
  details {
    min-width: 0;
    margin: 0;
    border-block-end: 1px solid var(--color-border);
    padding-block: var(--space-4);
  }
  summary {
    color: var(--color-text-muted);
    font-size: var(--text-small);
    font-weight: 750;
  }
  .badges { display: inline-flex; gap: var(--space-1); margin-inline-start: var(--space-2); vertical-align: middle; }
  .badge {
    min-inline-size: 1.5em;
    padding: 0 var(--space-1);
    border: 1px solid var(--color-info-border);
    border-radius: 999px;
    background: var(--color-info-surface);
    color: var(--color-text-muted);
    font-size: var(--text-small);
    line-height: 1.5;
    text-align: center;
  }
  .badge.warning { border-color: var(--color-warning-border); background: var(--color-warning-surface); color: var(--color-warning-text); }
  .badge.error { border-color: var(--color-error-border); background: var(--color-error-surface); color: var(--color-error-text); }
  details.compact {
    border: 0;
    padding-block: var(--space-1);
  }
  .compact > summary {
    font-size: inherit;
    font-weight: 600;
  }
</style>
