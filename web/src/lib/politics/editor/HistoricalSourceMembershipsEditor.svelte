<script lang="ts">
  import { historicalComponents } from '../scenario/effective';
  import { pollChoiceId } from '../reform-2026/vote-share/correspondences';
  import { Trash2 } from '@lucide/svelte';
  import type { PoliticsScenario } from '../scenario/schema';
  import { historicalChoicesConflict } from '../scenario/validation';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';

  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  let historical = $derived(historicalComponents(scenario));
  let sources = $derived([
    ...[...Map.groupBy(assets.sources, row => row.sourceId)].map(([id, options]) => {
      const poll = assets.polls.find(row => row.id === id);
      const date = poll?.date ?? assets.electionDates[id] ?? '';
      return { id, date, kind: poll ? 'poll' : 'election', label: poll?.surveyId ?? id, options };
    }),
    ...scenario.history.polls.added.map(poll => ({
      id: poll.id, date: poll.date, kind: 'poll', label: poll.surveyId,
      options: poll.normalized.map(option => ({ sourceId: poll.id, questionId: 'ballot',
        choiceId: pollChoiceId(poll.id, option.label), name: option.label, other: option.other }))
    }))
  ].sort((a, b) => a.date.localeCompare(b.date) || a.kind.localeCompare(b.kind) || a.id.localeCompare(b.id)));

  function declaration(row: (typeof assets.sources)[number]) {
    return scenario.history.sourceMemberships.find(item => item.sourceId === row.sourceId && item.choiceId === row.choiceId);
  }
  function historicalConflict(row: (typeof assets.sources)[number], id: string) {
    const question = assets.context.sources.find(source => source.id === row.sourceId && source.questionId === row.questionId);
    return scenario.history.sourceMemberships.some(item => item.sourceId === row.sourceId && item.questionId === row.questionId
      && item.members.includes(id) && historicalChoicesConflict(question, item.choiceId, row.choiceId));
  }

  function changeOption(row: (typeof assets.sources)[number],
    change: (entry: { members: string[]; m01Fractions?: Record<string, number> }) => void) {
    edit(s => editScenario(s, draft => {
      let entry = draft.history.sourceMemberships.find(item => item.choiceId === row.choiceId);
      if (!entry) {
        entry = { sourceId: row.sourceId, questionId: row.questionId, choiceId: row.choiceId, members: [] };
        draft.history.sourceMemberships.push(entry);
      }
      change(entry);
    }, assets.context));
  }

  function sourceMembers(row: (typeof assets.sources)[number], members: string[]) {
    changeOption(row, entry => {
      const fractions = entry.m01Fractions;
      if (!fractions || !Object.keys(fractions).some(id => !entry.members.includes(id))) {
        const weights = Object.fromEntries(members.map(id => [
          id, fractions && entry.members.includes(id) ? fractions[id] ?? 0 : 1 / members.length
        ]));
        const total = Object.values(weights).reduce((sum, value) => sum + value, 0);
        if (total > 0) entry.m01Fractions = Object.fromEntries(Object.entries(weights).map(([id, value]) => [id, value / total]));
        else if (members.length) entry.m01Fractions = Object.fromEntries(members.map(id => [id, 1 / members.length]));
        else delete entry.m01Fractions;
      }
      entry.members = members;
    });
  }

  function fraction(row: (typeof assets.sources)[number], id: string, value: string) {
    changeOption(row, entry => {
      const fractions = entry.m01Fractions ??= Object.fromEntries(entry.members.map(member => [member, 1 / entry.members.length]));
      if (value.trim() === '') delete fractions[id];
      else fractions[id] = Number(value) / 100;
    });
  }
</script>

{#if sources.length}
  {#each sources as source (source.kind + ':' + source.id)}
    <div class={source.kind === 'election' ? 'source-election' : 'source-poll'}>
    <LazySection title={`${source.kind === 'election' ? 'ELEZIONE' : 'SONDAGGIO'} · ${source.date} · ${source.label}`}>
      {#each source.options as row (row.choiceId)}
        <LazySection title={row.name}>
          {#if row.other}
            <p>“Altri” comprende le componenti ammissibili rimaste fuori dalle opzioni nominate.</p>
          {:else}
            {@const current = declaration(row)}
            {@const members = current?.members ?? []}
            {#each members as id (id)}
              {@const name = historical.find(component => component.id === id)?.name ?? id}
              <div class="component-row"><span>{name}</span><button class="remove-component" type="button" data-variant="danger" aria-label={`Rimuovi membro ${name}`} title={`Rimuovi membro ${name}`} onclick={() => sourceMembers(row, members.filter(member => member !== id))}><Trash2 size={16} aria-hidden="true" /></button></div>
            {/each}
            <label data-field>Aggiungi membro storico<select value="" onchange={event => { if (event.currentTarget.value) sourceMembers(row, [...members, event.currentTarget.value]); }}>
              <option value="">Scegli componente</option>
              {#each historical.filter(component => !members.includes(component.id)) as component (component.id)}
                {@const conflict = historicalConflict(row, component.id)}
                <option value={component.id} disabled={conflict}>{component.name}{conflict ? ' — usato in un’opzione concorrente' : ''}</option>
              {/each}
            </select></label>
            {#if capabilities(scenario).generator.sourceCompositions && members.length}
              {@const weights = current?.m01Fractions}
              {@const ids = weights && Object.keys(weights).some(id => !members.includes(id)) ? Object.keys(weights) : members}
              <p>Frazioni M01 · Totale: {weights ? Object.values(weights).reduce((a, b) => a + b, 0) * 100 : 100}%.</p>
              {#each ids as id (id)}
                {@const name = scenario.subjects.components.find(component => component.id === id)?.name ?? scenario.newComponents.find(component => component.id === id)?.name ?? id}
                <label data-field>Frazione {name} (%)<input type="number" min="0" max="100" step="any" value={weights ? (weights[id] ?? 0) * 100 : 100 / ids.length} onchange={event => fraction(row, id, event.currentTarget.value)} /></label>
              {/each}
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
