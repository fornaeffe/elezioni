<script lang="ts">
  import type { VoteEffectSessionView } from './session';
  import ScrollRegion from '$lib/ui/ScrollRegion.svelte';
  import { formatVoteEffectBounds, voteEffectUtilityRows } from './result-tables';
  let { result, weights, onchange }: { result: VoteEffectSessionView; weights: Readonly<Record<string, number>>; onchange: (id: string, value: number) => void } = $props();
  const scores = $derived(voteEffectUtilityRows(result, weights));
  const neutral = $derived(Object.values(weights).every(w => !w));
  const ratings = [{ value: -2, name: 'Molto sfavorevole' }, { value: -1, name: 'Sfavorevole' },
    { value: 0, name: 'Neutrale' }, { value: 1, name: 'Favorevole' }, { value: 2, name: 'Molto favorevole' }];
</script>
<section aria-labelledby="vote-effect-utility">
  <h3 id="vote-effect-utility">Quale voto ha l’effetto più favorevole per te?</h3>
  <p>Valuta l’elezione dei diversi destinatari da −2 a +2. Il punteggio usa gli effetti medi nazionali sul totale dei rami rinnovati.
    Cambiare queste valutazioni non richiede nuove simulazioni.</p>
  <details>
    <summary>Valutazioni personali degli eletti</summary>
    <fieldset>
      <legend>Valutazione dei destinatari</legend>
      {#each result.layout.units as unit (unit.id)}
        <label>{unit.name}<select aria-label={`Valutazione ${unit.name}`} value={weights[unit.id] ?? 0} onchange={e => onchange(unit.id, Number(e.currentTarget.value))}>
          {#each ratings as r (r.value)}<option value={r.value}>{r.value > 0 ? '+' : ''}{r.value} · {r.name}</option>{/each}
        </select></label>
      {/each}
    </fieldset>
    {#if result.layout.law === 'politiche-r-parity-v1'}<p>Gli uninominali di coalizione sono unità separate dalle liste: lo stesso eletto non viene valutato due volte.</p>{/if}
  </details>
  {#if neutral}<p class="explanation">Tutte le valutazioni sono neutrali: i punteggi sono zero. Imposta le tue valutazioni per confrontare gli effetti.</p>{/if}
  <ScrollRegion label="Punteggi nazionali, scorrimento orizzontale">
    <table>
      <caption>Effetto pesato per un milione di voti aggiunti alla lista in ciascun ramo selezionato</caption>
      <thead><tr><th scope="col">Lista votata</th><th scope="col">Punteggio nazionale</th>
        {#each scores[0]?.components ?? [] as c (c.chamber)}<th scope="col">Componente {c.chamber === 'camera' ? 'Camera' : 'Senato'}</th>{/each}
      </tr></thead>
      <tbody>{#each scores as row (row.listId)}<tr><th scope="row">{row.name}</th><td>{formatVoteEffectBounds(row.score)}</td>
        {#each row.components as c (c.chamber)}<td>{formatVoteEffectBounds(c.score)}</td>{/each}
      </tr>{/each}</tbody>
    </table>
  </ScrollRegion>
  <p class="explanation">Un valore più alto indica un effetto stimato più favorevole secondo le tue valutazioni.
    L’ordine delle liste è quello dello scenario: intervalli sovrapposti e poche osservazioni non certificano una graduatoria.
    h rimane il denominatore anche quando vengono aggiunti h voti sia alla Camera sia al Senato.</p>
</section>
<style>
  section { min-width: 0; }
  details { margin-block: var(--space-4); }
  fieldset { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 16rem), 1fr)); gap: var(--space-3); border: 1px solid var(--color-border); margin-block: var(--space-3); }
  label { display: grid; gap: var(--space-1); }
  table { width: 100%; border-collapse: collapse; }
  caption { text-align: start; font-weight: 600; padding-block: var(--space-3); }
  th, td { padding: var(--space-3); text-align: start; border-bottom: 1px solid var(--color-border); }
  thead { background: var(--color-surface-muted); }
  td { font-variant-numeric: tabular-nums; }
  .explanation { color: var(--color-text-muted); font-size: var(--text-small); }
</style>
