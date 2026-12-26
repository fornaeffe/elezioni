<script lang="ts">
  import { majorityProbability, type MajorityResult } from './majority';
  let { result }: { result: MajorityResult } = $props();
</script>
<div class="values">
  {#each result.chambers as row (row.chamber)}
    <div>
      <strong>{row.chamber === 'camera' ? 'Camera' : 'Senato'}</strong>
      <p>Soglia: {row.threshold} su {row.seats} seggi simulati</p>
      <p>Maggioranza: <strong>{majorityProbability(row,result.requested)}</strong></p>
      <p>Mediana {row.exact < result.requested ? 'sugli esiti disponibili' : 'dei seggi'}:
        <strong>{row.median?.toLocaleString('it-IT') ?? 'n.d.'}</strong> ({row.exact}/{result.requested})</p>
      <p>Esiti sconosciuti: {row.unknown}/{result.requested}</p>
    </div>
  {/each}
</div>
{#if result.joint}
  <p>Maggioranza contemporanea Camera–Senato: <strong>{majorityProbability(result.joint,result.requested)}</strong>;
    esiti sconosciuti: {result.joint.unknown}/{result.requested}.</p>
{/if}
<style>
  .values { display: flex; flex-wrap: wrap; gap: var(--space-4); }
  .values > div { flex: 1 1 14rem; min-width: 0; }
  p { font-size: var(--text-small); margin-block: var(--space-2); }
</style>
