<script lang="ts">
  import type { Snippet } from 'svelte';
  import type { parliamentLayout, ParliamentGroup } from './parliament-layout';
  import { displayNumber } from './chart-builders';

  let { groups, layout, chamber, selection, onToggle, center }: {
    groups: ParliamentGroup[];
    layout: ReturnType<typeof parliamentLayout>;
    chamber: string;
    selection: ReadonlyMap<string, boolean | 'mixed'>;
    onToggle: (id: string) => void;
    center?: Snippet;
  } = $props();
  let focused = $state<string | null>(null);
  // A new layout/grouping invalidates the last pointer target. Pointer events
  // can override this derived until the next view change, without an effect.
  let hovered = $derived.by<string | null>(() => { groups; layout; return null; });
  const interiorPath = $derived(`M ${layout.interior.x - layout.interior.radius} ${layout.interior.y} a ${layout.interior.radius} ${layout.interior.radius} 0 0 1 ${2 * layout.interior.radius} 0 Z`);
  const dotsByGroup = $derived.by(() => {
    const dots = groups.map(() => [] as typeof layout.dots);
    for (const dot of layout.dots) dots[dot.group].push(dot);
    return dots;
  });
  const total = $derived(groups.some(g => g.mean !== null) ? groups.reduce((sum, g) => sum + (g.mean ?? 0), 0) : null);
  const minimum = $derived(groups.some(g => g.minimum || g.mean === null));
  const description = $derived(`${chamber}: ${total === null ? 'eletti medi non disponibili' : `${minimum ? 'almeno ' : ''}${displayNumber(total)} eletti medi`}. Selezione anche nella legenda.`);
  const meanLabel = (g: ParliamentGroup) => g.mean === null ? 'n.d.' : `${g.minimum ? '≥ ' : ''}${displayNumber(g.mean)}`;
</script>

<figure>
  <svg viewBox="0 0 520 280" role="group" aria-label={description} onpointerleave={() => hovered = null}>
    {#each groups as group, index (group.id)}
      <g role="button" tabindex="-1" aria-label={group.name} aria-pressed={selection.get(group.id) ?? false}
        data-selected={String(selection.get(group.id) ?? false)} data-focused={focused === group.id}
        data-hovered={hovered === group.id}
        onpointerenter={(event) => { if (event.pointerType !== 'touch') hovered = group.id; }}
        onclick={() => onToggle(group.id)}
        onkeydown={(event) => {
          if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); onToggle(group.id); }
        }}>
        {#each dotsByGroup[index] as dot, i (i)}
          <circle class="halo" cx={dot.x} cy={dot.y} r={layout.radius * 1.23} />
          <circle class="seat" cx={dot.x} cy={dot.y} r={layout.radius} fill={group.color}>
            <title>{group.name}: {meanLabel(group)} eletti medi. Clicca per selezionare o deselezionare.</title>
          </circle>
        {/each}
      </g>
    {/each}
    <path d={interiorPath} fill="transparent" pointer-events="fill" aria-hidden="true"
      onpointerenter={() => hovered = null} />
    <g transform={`translate(${layout.interior.x}, ${layout.interior.y})`} pointer-events="none">
      {@render center?.()}
    </g>
  </svg>
  <figcaption>
    <strong>{chamber}: {total === null ? 'n.d.' : `${minimum ? '≥ ' : ''}${displayNumber(total)}`} eletti medi</strong>
    <p>Un pallino rappresenta un eletto. Le medie delle singole liste e delle altre unità sono arrotondate ai seggi interi conservando il totale arrotondato; la legenda riporta le medie prima dell’arrotondamento. Cambiando raggruppamento, ogni pallino mantiene la propria posizione e passa dalla lista alla relativa coalizione. L’ordine segue quello dei soggetti nello scenario, senza indicare una collocazione politica.</p>
    <p>Clicca un pallino o una voce della legenda per comporre la maggioranza. L’anello indica la selezione; l’anello tratteggiato indica una coalizione selezionata in parte.</p>
    {#if groups.some(g => g.mean === null)}
      <p>Le medie non disponibili (n.d.) restano selezionabili nella legenda, senza pallini. Quando sono disponibili solo alcune medie, il totale rappresentato è un minimo.</p>
    {/if}
    <ul aria-label="Eletti medi per soggetto">
      {#each groups as group (group.id)}
        {@const state = selection.get(group.id) ?? false}
        <li>
          <button type="button" aria-label={group.name} aria-pressed={state} data-selected={String(state)}
            onfocus={() => focused = group.id} onblur={() => focused = null} onclick={() => onToggle(group.id)}>
            <span class="swatch" style:background={group.color}></span><span>{group.name}</span><strong>{meanLabel(group)}</strong>
            {#if state}<small>{state === 'mixed' ? 'Selezione parziale' : 'Selezionato'}</small>{/if}
          </button>
        </li>
      {/each}
    </ul>
  </figcaption>
</figure>

<style>
  figure { margin: 0; }
  svg { display: block; inline-size: 100%; max-inline-size: 55rem; margin-inline: auto; }
  /* SVG groups otherwise receive a rectangular browser focus outline. Their
     focus indicator follows the seats instead; legend buttons keep the native outline. */
  g { cursor: pointer; outline: none; }
  .halo { fill: none; stroke: var(--color-text); stroke-width: 1.5; opacity: 0; pointer-events: none; }
  g[data-selected=true] .halo, g[data-selected=mixed] .halo { opacity: 1; }
  g[data-selected=mixed] .halo { stroke-dasharray: 2 2; }
  g[data-hovered=true] .seat { stroke: var(--color-text); stroke-width: 1; }
  g:focus-visible .seat, g[data-focused=true] .seat { stroke: var(--color-focus); stroke-width: 2; }
  figcaption > strong { display: block; text-align: center; }
  p { color: var(--color-text-muted); font-size: var(--text-small); line-height: 1.5; }
  ul { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 18rem), 1fr)); gap: var(--space-3) var(--space-4); padding: 0; list-style: none; }
  li { min-inline-size: 0; }
  button { display: grid; grid-template-columns: .8rem 1fr auto; align-items: baseline; gap: var(--space-2); inline-size: 100%; block-size: 100%; text-align: start; font-size: var(--text-small); }
  button[data-selected=true], button[data-selected=mixed] { border-color: var(--color-text); }
  button[data-selected=mixed] { border-style: dashed; }
  button > span { overflow-wrap: anywhere; }
  button > strong { font-variant-numeric: tabular-nums; }
  small { grid-column: 2 / -1; color: var(--color-text-muted); }
  .swatch { inline-size: .8rem; block-size: .8rem; border-radius: 50%; }
</style>
