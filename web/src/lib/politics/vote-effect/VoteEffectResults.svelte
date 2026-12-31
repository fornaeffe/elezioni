<script lang="ts">
  import type { VoteEffectSessionView } from './session';
  import ScrollRegion from '$lib/ui/ScrollRegion.svelte';
  import { formatVoteEffectBounds, voteEffectListName, voteEffectRows, voteEffectScopeName } from './result-tables';
  let { result }: { result: VoteEffectSessionView } = $props();
  const uid = $props.id();
  let list = $derived(result.statistics?.alternatives[0]?.listId ?? '');
  let scope = $derived(result.layout.scopes.find(s => s.id === 'national:total')!.id);
  const rows = $derived(voteEffectRows(result, list, scope));
</script>

<section aria-labelledby="vote-effect-measures">
  <h3 id="vote-effect-measures">Effetti sugli eletti</h3>
  <div class="selectors">
    <div class="selector"><label for={`${uid}-list`}>Lista votata</label><select id={`${uid}-list`} bind:value={list}>
      {#each result.statistics?.alternatives ?? [] as a (a.listId)}<option value={a.listId}>{voteEffectListName(result, a.listId)}</option>{/each}
    </select></div>
    <div class="selector"><label for={`${uid}-scope`}>Ambito dei risultati</label><select id={`${uid}-scope`} bind:value={scope}>
      {#each result.layout.scopes as s (s.id)}<option value={s.id}>{voteEffectScopeName(s)}</option>{/each}
    </select></div>
  </div>
  <p>δ è la differenza di eletti fra scrutinio con voti aggiunti e scrutinio originale, nella stessa simulazione.</p>
  <ScrollRegion label="Tabella degli effetti, scorrimento orizzontale">
    <table>
      <caption>Voti aggiunti a {voteEffectListName(result, list)} · {voteEffectScopeName(result.layout.scopes.find(s => s.id === scope)!)}</caption>
      <thead><tr><th scope="col">Destinatario</th><th scope="col">Stima P(δ &gt; 0)</th><th scope="col">Stima P(δ &lt; 0)</th><th scope="col">Variazione media dei seggi</th><th scope="col">Effetto medio per voto</th><th scope="col">Coppie con δ esatto</th></tr></thead>
      <tbody>{#each rows as row (row.unit.id)}
        <tr><th scope="row">{row.unit.name}</th>
          <td class="gain"><strong>{formatVoteEffectBounds(row.positive, true)}</strong><small>{row.positive.events} aumenti osservati · {row.positive.unknown} esiti ignoti</small></td>
          <td class="loss"><strong>{formatVoteEffectBounds(row.negative, true)}</strong><small>{row.negative.events} diminuzioni osservate · {row.negative.unknown} esiti ignoti</small></td>
          <td>{formatVoteEffectBounds(row.mean)}</td><td>{formatVoteEffectBounds(row.perVote)}</td>
          <td>{row.exactPairs}/{result.layout.requested}</td>
        </tr>
      {/each}</tbody>
    </table>
  </ScrollRegion>
  <p class="explanation">Le probabilità sono stime sul blocco di h voti. La media per voto è E[δ]/h.
    I limiti fra parentesi descrivono gli esiti ignoti, compresi gli ID non ancora confrontati; il denominatore resta {result.layout.requested}.
    Non sono intervalli di confidenza Monte Carlo.</p>
  {#if rows.some(r => r.positive.events === 0 && r.negative.events === 0)}
    <p class="explanation">Dove gli eventi osservati sono zero, nessun cambiamento è stato osservato nelle coppie note: questo non dimostra che la probabilità reale sia nulla.</p>
  {/if}
</section>
<style>
  section { min-width: 0; }
  .selectors { display: flex; flex-wrap: wrap; gap: var(--space-4); }
  .selector { display: grid; gap: var(--space-1); flex: 1 1 16rem; }
  table { width: 100%; border-collapse: collapse; }
  caption { text-align: start; font-weight: 600; padding-block-end: var(--space-3); }
  th, td { padding: var(--space-3); text-align: start; border-bottom: 1px solid var(--color-border); vertical-align: top; }
  thead { background: var(--color-surface-muted); }
  td { font-variant-numeric: tabular-nums; min-width: 8rem; }
  tbody th { min-width: 12rem; }
  small { display: block; color: var(--color-text-muted); margin-block-start: var(--space-1); }
  .gain strong { color: var(--color-accent); }
  .loss strong { color: var(--color-warning-text); }
  .explanation { color: var(--color-text-muted); font-size: var(--text-small); }
</style>
