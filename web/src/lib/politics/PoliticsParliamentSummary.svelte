<script lang="ts">
  import type { MajorityCatalogue, MajorityResult } from './majority';
  import { majorityOutcome, majorityProbability } from './majority';
  import type { Chamber } from './scenario/schema';
  import { parliamentSelectedSeats } from './parliament';
  import { displayNumber } from '../results/chart-builders';

  let { catalogue, ids, chamber, result }: {
    catalogue: MajorityCatalogue; ids: readonly string[]; chamber: Chamber;
    result: Promise<MajorityResult> | null;
  } = $props();
  const selected = $derived(parliamentSelectedSeats(catalogue, ids, chamber));
  const single = $derived(catalogue.simulation !== undefined);
</script>

<g role="group" aria-label="Statistiche della selezione" aria-live="polite" aria-atomic="true">
  <text y="-66">{single ? 'eletti' : 'media'}: <tspan>{selected.value === null ? 'n.d.' : `${selected.minimum ? '≥ ' : ''}${displayNumber(selected.value)}`}</tspan>
    <title>{single ? 'Eletti delle unità selezionate; ≥ indica un minimo confermato.' : 'Somma dei seggi medi delle unità selezionate; ≥ indica una media minima.'}</title>
  </text>
  {#if result}
    {#await result}
      {@render statistics('…', '…', 'Aggiornamento delle statistiche…')}
    {:then value}
      {@const row = value.chambers.find(r => r.chamber === chamber)}
      {@render statistics(row?.median?.toLocaleString('it-IT') ?? 'n.d.', row ? single ? row.unknown ? 'n.d.' : majorityOutcome(row) : majorityProbability(row, value.requested) : 'n.d.',
        row ? single ? `Maggioranza: almeno ${row.threshold} seggi. Esito della simulazione ${value.simulation}.${row.unknown ? ' Non determinabile con i dati disponibili.' : ''}` : `Mediana della somma su ${row.exact}/${value.requested} esiti esatti disponibili. Maggioranza: almeno ${row.threshold} seggi; ${row.unknown}/${value.requested} esiti sconosciuti.` : 'Statistiche non disponibili per questo ramo.')}
    {:catch}
      {@render statistics('n.d.', 'n.d.', 'Calcolo non riuscito. Consulta i dettagli nel compositore di maggioranze.')}
    {/await}
  {:else}
    {@render statistics('n.d.', 'n.d.', 'Statistiche non disponibili.')}
  {/if}
</g>

{#snippet statistics(median: string, probability: string, description: string)}
  {#if !single}<text y="-40">mediana: <tspan>{median}</tspan><title>{description}</title></text>{/if}
  <text y="-14">maggioranza: <tspan>{probability}</tspan><title>{description}</title></text>
{/snippet}

<style>
  text { text-anchor: middle; fill: var(--color-text); font-size: 18px; font-variant-numeric: tabular-nums; }
  tspan { font-weight: 700; }
</style>
