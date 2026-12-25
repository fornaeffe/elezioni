<script lang="ts">
  import { parliamentLayout, type ParliamentGroup } from './parliament-layout';
  import { displayNumber } from './chart-builders';

  let { groups, chamber }: { groups: ParliamentGroup[]; chamber: string } = $props();
  const layout = $derived(parliamentLayout(groups.map(g => g.mean)));
  const total = $derived(groups.reduce((sum, g) => sum + g.mean, 0));
  const minimum = $derived(groups.some(g => g.minimum));
</script>

<figure>
  <svg viewBox="0 0 520 280" role="img" aria-label={`${chamber}: ${minimum ? 'almeno ' : ''}${displayNumber(total)} eletti medi. Dettaglio nella legenda.`}>
    {#each layout.dots as dot, i (i)}
      <circle cx={dot.x} cy={dot.y} r={layout.radius} fill={groups[dot.group].color}>
        <title>{groups[dot.group].name}: {groups[dot.group].minimum ? '≥ ' : ''}{displayNumber(groups[dot.group].mean)} eletti medi</title>
      </circle>
    {/each}
  </svg>
  <figcaption>
    <strong>{chamber}: {minimum ? '≥ ' : ''}{displayNumber(total)} eletti medi</strong>
    <p>Un pallino rappresenta un eletto. Le medie sono arrotondate ai seggi interi conservando il totale arrotondato; la legenda riporta le medie prima dell’arrotondamento. L’ordine segue quello dei soggetti nello scenario, senza indicare una collocazione politica.</p>
    <ul aria-label="Eletti medi per soggetto">
      {#each groups as group (group.id)}
        <li><span class="swatch" style:background={group.color}></span><span>{group.name}</span><strong>{group.minimum ? '≥ ' : ''}{displayNumber(group.mean)}</strong></li>
      {/each}
    </ul>
  </figcaption>
</figure>

<style>
  figure { margin: 0; }
  svg { display: block; inline-size: 100%; max-inline-size: 55rem; margin-inline: auto; }
  figcaption > strong { display: block; text-align: center; }
  p { color: var(--color-text-muted); font-size: var(--text-small); line-height: 1.5; }
  ul { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 18rem), 1fr)); gap: var(--space-3) var(--space-4); padding: 0; list-style: none; }
  li { display: grid; grid-template-columns: .8rem 1fr auto; align-items: baseline; gap: var(--space-2); font-size: var(--text-small); }
  li > span { overflow-wrap: anywhere; }
  li > strong { font-variant-numeric: tabular-nums; }
  .swatch { inline-size: .8rem; block-size: .8rem; border-radius: 50%; }
</style>
