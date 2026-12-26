<script lang="ts">
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import { majorityProbability } from './majority';
  import type { Chamber } from './scenario/schema';
  import { parliamentSelectedMean } from './parliament';
  import { displayNumber } from '../results/chart-builders';

  let { catalogue, ids, chamber, result }: {
    catalogue: MajorityCatalogue; ids: readonly string[]; chamber: Chamber;
    result: Promise<MajorityResult> | null;
  } = $props();
  const selected = $derived(parliamentSelectedMean(catalogue, ids, chamber));
</script>

<g role="group" aria-label="Statistiche della selezione" aria-live="polite" aria-atomic="true">
  <text y="-66">media: <tspan>{selected.mean === null ? 'n.d.' : `${selected.minimum ? '≥ ' : ''}${displayNumber(selected.mean)}`}</tspan>
    <title>Somma dei seggi medi delle unità selezionate; ≥ indica una media minima.</title>
  </text>
  {#if result}
    {#await result}
      {@render statistics('…', '…', 'Aggiornamento delle statistiche…')}
    {:then value}
      {@const row = value.chambers.find(r => r.chamber === chamber)}
      {@render statistics(row?.median?.toLocaleString('it-IT') ?? 'n.d.', row ? majorityProbability(row, value.requested) : 'n.d.',
        row ? `Mediana della somma su ${row.exact}/${value.requested} esiti esatti disponibili. Maggioranza: almeno ${row.threshold} seggi; ${row.unknown}/${value.requested} esiti sconosciuti.` : 'Statistiche non disponibili per questo ramo.')}
    {:catch}
      {@render statistics('n.d.', 'n.d.', 'Calcolo non riuscito. Consulta i dettagli nel compositore di maggioranze.')}
    {/await}
  {:else}
    {@render statistics('n.d.', 'n.d.', 'Statistiche non disponibili.')}
  {/if}
</g>

{#snippet statistics(median: string, probability: string, description: string)}
  <text y="-40">mediana: <tspan>{median}</tspan><title>{description}</title></text>
  <text y="-14">maggioranza: <tspan>{probability}</tspan><title>{description}</title></text>
{/snippet}

<style>
  text { text-anchor: middle; fill: var(--color-text); font-size: 18px; font-variant-numeric: tabular-nums; }
  tspan { font-weight: 700; }
</style>
