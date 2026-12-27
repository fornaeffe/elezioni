<script lang="ts">
  import { majorityOutcome, majorityProbability, type MajorityResult } from './majority';
  let { result }: { result: MajorityResult } = $props();
</script>
<div class="values">
  {#each result.chambers as row (row.chamber)}
    <div>
      <strong>{row.chamber === 'camera' ? 'Camera' : 'Senato'}</strong>
      <p>Soglia: {row.threshold} su {row.seats} seggi simulati</p>
      {#if result.simulation !== undefined}
        <p>Eletti: <strong>{row.observation?.exact?.toLocaleString('it-IT') ?? (row.observation && row.observation.confirmed > 0 ? `≥ ${row.observation.confirmed.toLocaleString('it-IT')}` : 'n.d.')}</strong></p>
        <p>Maggioranza: <strong>{majorityOutcome(row)}</strong></p>
      {:else}
      <p>Maggioranza: <strong>{majorityProbability(row,result.requested)}</strong></p>
      <p>Mediana {row.exact < result.requested ? 'sugli esiti disponibili' : 'dei seggi'}:
        <strong>{row.median?.toLocaleString('it-IT') ?? 'n.d.'}</strong> ({row.exact}/{result.requested})</p>
      <p>Esiti sconosciuti: {row.unknown}/{result.requested}</p>
      {/if}
    </div>
  {/each}
</div>
{#if result.joint}
  <p>Maggioranza contemporanea Camera–Senato: <strong>{result.simulation !== undefined ? majorityOutcome(result.joint) : majorityProbability(result.joint,result.requested)}</strong>{#if result.simulation === undefined};
    esiti sconosciuti: {result.joint.unknown}/{result.requested}{/if}.</p>
{/if}
<style>
  .values { display: flex; flex-wrap: wrap; gap: var(--space-4); }
  .values > div { flex: 1 1 14rem; min-width: 0; }
  p { font-size: var(--text-small); margin-block: var(--space-2); }
</style>
