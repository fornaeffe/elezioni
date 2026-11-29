<script lang="ts">
  import type { PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import { pollChoiceId } from '../reform-2026/vote-share/correspondences';
  import LazySection from './LazySection.svelte';

  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  let sources = $derived([
    ...[...new Map(assets.sources.map(row => [row.sourceId, row])).values()].map(source => {
      const eventDate = assets.electionDates[source.sourceId] ?? assets.context.sources.find(row => row.id === source.sourceId)?.availableDate ?? '';
      const choices = assets.sources.filter(row => row.sourceId === source.sourceId);
      return { id: source.sourceId, date: eventDate ?? '', kind: 'election' as const,
        label: `${source.sourceId} · ${choices[0]?.name ?? ''}`, options: choices };
    }),
    ...[
      ...assets.polls.filter(poll => scenario.history.polls.selected.includes(poll.id)),
      ...scenario.history.polls.added
    ].map(poll => ({ id: poll.id, date: poll.fieldworkEnd || poll.date, kind: 'poll' as const,
      label: poll.surveyId || poll.citation, options: poll.normalized.map(option => ({
        sourceId: poll.id, questionId: poll.id, choiceId: pollChoiceId(poll.id, option.label),
        name: option.label, members: option.members, other: option.other
      })) }))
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
  <p>Le fonti sono ordinate per data. Le appartenenze dei sondaggi sono mostrate come registrate; le appartenenze delle elezioni possono essere dichiarate qui.</p>
  {#each sources as source (source.kind + ':' + source.id)}
    <div class={source.kind === 'election' ? 'source-election' : 'source-poll'}>
    <LazySection title={`${source.kind === 'election' ? 'ELEZIONE' : 'SONDAGGIO'} · ${source.date} · ${source.label}`}>
      {#each source.options as row (row.choiceId)}
        <LazySection title={row.name}>
          {#if source.kind === 'poll'}
            <p>Appartenenza registrata nella fonte: {row.members.map(id => assets.components.find(component => component.id === id)?.name ?? id).join(', ') || 'nessun componente'}.</p>
            <p>I membri dei sondaggi non sono modificabili in questo editor.</p>
          {:else if row.other}
            <p>“Altri” è il complemento delle opzioni offerte; i membri non sono modificabili.</p>
          {:else}
            {@const members = declaration(row)?.members ?? row.members}
            {#each members as id (id)}
              {@const name = assets.components.find(component => component.id === id)?.name ?? id}
              <p>{name}<button onclick={() => sourceMembers(row, members.filter(member => member !== id))}>Rimuovi membro {name}</button></p>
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
  input[type=number] { inline-size: 8rem; }
  @media (width <= 650px) { input[type=number] { inline-size: 100%; } }
</style>
