<script lang="ts">
  import { Trash2 } from '@lucide/svelte';
  import type { PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';

  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  let sources = $derived([
    ...[...new Map(assets.sources.map(row => [row.sourceId, row])).values()].map(source => {
      const choices = assets.sources.filter(row => row.sourceId === source.sourceId);
      const poll = assets.polls.find(row => row.id === source.sourceId);
      const date = poll?.date ?? assets.electionDates[source.sourceId] ??
        assets.context.sources.find(row => row.id === source.sourceId)?.availableDate ?? '';
      return { id: source.sourceId, date, kind: poll ? 'poll' as const : 'election' as const,
        label: poll?.surveyId ?? source.sourceId, options: choices };
    })
  ].sort((a, b) => a.date.localeCompare(b.date) || a.kind.localeCompare(b.kind) || a.id.localeCompare(b.id)));

  function declaration(row: (typeof assets.sources)[number]) {
    return scenario.history.sourceMemberships.find(item => item.sourceId === row.sourceId && item.choiceId === row.choiceId);
  }
  function composition(row: (typeof assets.sources)[number]) {
    return scenario.modelSettings.M01.compositions.find(item => item.sourceId === row.sourceId && item.choiceId === row.choiceId);
  }
  function historicalConflict(row: (typeof assets.sources)[number], id: string) {
    return scenario.history.sourceMemberships.some(item => item.sourceId === row.sourceId && item.questionId === row.questionId && item.choiceId !== row.choiceId && item.members.includes(id));
  }

  function sourceMembers(row: (typeof assets.sources)[number], members: readonly string[]) {
    edit(s => editScenario(s, n => {
      n.history.sourceMemberships = [...n.history.sourceMemberships.filter(item => !(item.sourceId === row.sourceId && item.choiceId === row.choiceId)),
        { sourceId: row.sourceId, questionId: row.questionId, choiceId: row.choiceId, members: [...members], provenance: 'Dichiarazione utente; conteggi originali invariati' }];
    }, assets.context));
  }

  function fraction(row: (typeof assets.sources)[number], id: string, value: string) {
    edit(s => editScenario(s, n => {
      let item = n.modelSettings.M01.compositions.find(entry => entry.sourceId === row.sourceId && entry.choiceId === row.choiceId);
      if (!item) {
        item = { sourceId: row.sourceId, questionId: row.questionId, choiceId: row.choiceId, fractions: {}, provenance: 'Composizione dichiarata, non conteggi osservati', proxy: false };
        n.modelSettings.M01.compositions.push(item);
      }
      if (value.trim() === '') delete item.fractions[id]; else item.fractions[id] = Number(value) / 100;
    }, assets.context));
  }

  function restore(row: (typeof assets.sources)[number]) {
    edit(s => editScenario(s, n => {
      n.history.sourceMemberships = n.history.sourceMemberships.filter(item => !(item.sourceId === row.sourceId && item.choiceId === row.choiceId));
    }, assets.context));
  }
</script>

{#if sources.length}
  {#each sources as source (source.kind + ':' + source.id)}
    <div class={source.kind === 'election' ? 'source-election' : 'source-poll'}>
    <LazySection title={`${source.kind === 'election' ? 'ELEZIONE' : 'SONDAGGIO'} · ${source.date} · ${source.label}`}>
      {#each source.options as row (row.choiceId)}
        <LazySection title={row.name}>
          {#if row.other}
            <p>“Altri” è il complemento delle opzioni offerte; i membri non sono modificabili.</p>
          {:else}
            {@const members = declaration(row)?.members ?? row.members}
            {#each members as id (id)}
              {@const name = assets.components.find(component => component.id === id)?.name ?? id}
              <div class="component-row"><span>{name}</span><button class="remove-component" type="button" data-variant="danger" aria-label={`Rimuovi membro ${name}`} title={`Rimuovi membro ${name}`} onclick={() => sourceMembers(row, members.filter(member => member !== id))}><Trash2 size={16} aria-hidden="true" /></button></div>
            {/each}
            <label data-field>Aggiungi membro storico<select value="" onchange={event => { if (event.currentTarget.value) sourceMembers(row, [...members, event.currentTarget.value]); }}>
              <option value="">Scegli componente</option>
              {#each assets.components.filter(component => !members.includes(component.id)) as component (component.id)}
                <option value={component.id} disabled={historicalConflict(row, component.id)}>{component.name}{historicalConflict(row, component.id) ? ' — usato in altra opzione della fonte' : ''}</option>
              {/each}
            </select></label>
            <p>Provenienza: {declaration(row)?.provenance ?? 'Fonte originale vincolata'}</p>
            <button onclick={() => restore(row)}>Ripristina membri della fonte</button>
            {#if capabilities(scenario).generator.sourceCompositions}
              {@const currentComposition = composition(row)}
              <p>Composizione M01: frazioni percentuali, somma richiesta 100%. Non sono conteggi osservati. Totale: {Object.values(currentComposition?.fractions ?? {}).reduce((a, b) => a + b, 0) * 100}%.</p>
              {#each [...new Set([...members, ...Object.keys(currentComposition?.fractions ?? {})])] as id (id)}
                <label data-field>Frazione {id} (%)<input type="number" min="0" max="100" step="any" value={currentComposition?.fractions[id] === undefined ? '' : currentComposition.fractions[id] * 100} onchange={event => fraction(row, id, event.currentTarget.value)} /></label>
              {/each}
              {#if currentComposition}
                <label data-field>Provenienza composizione<input value={currentComposition.provenance} onchange={event => edit(s => editScenario(s, n => { n.modelSettings.M01.compositions.find(item => item.sourceId === row.sourceId && item.choiceId === row.choiceId)!.provenance = event.currentTarget.value; }))} /></label>
                <button onclick={() => edit(s => editScenario(s, n => { n.modelSettings.M01.compositions = n.modelSettings.M01.compositions.filter(item => !(item.sourceId === row.sourceId && item.choiceId === row.choiceId)); }, assets.context))}>Rimuovi composizione esplicita</button>
                <p>Senza composizione esplicita, M01 usa l’allocazione uguale tra i membri dichiarati; non sono conteggi osservati.</p>
              {/if}
            {/if}
          {/if}
        </LazySection>
      {/each}
    </LazySection>
    </div>
  {/each}
{:else}
  <p>Nessuna fonte storica disponibile.</p>
{/if}

<style>
  .source-election { border-inline-start: 0.25rem solid var(--color-accent); padding-inline-start: var(--space-2); }
  .source-poll { border-inline-start: 0.25rem dashed var(--color-info-border); padding-inline-start: var(--space-2); }
  .component-row { display: flex; align-items: center; gap: var(--space-2); }
  .remove-component { inline-size: 1.75rem; block-size: 1.75rem; justify-content: center; padding: 0; }
  input[type=number] { inline-size: 8rem; }
  @media (width <= 650px) { input[type=number] { inline-size: 100%; } }
</style>
