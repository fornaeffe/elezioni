<script lang="ts">
  import type { PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';

  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  let source = $state(''), choice = $state('');
  let sources = $derived([...new Set(assets.sources.map(s => s.sourceId))]);
  let selected = $derived(assets.sources.find(s => s.sourceId === source && s.choiceId === choice));
  let declaration = $derived(scenario.history.sourceMemberships.find(s => s.sourceId === source && s.choiceId === choice));
  let composition = $derived(scenario.modelSettings.M01.compositions.find(s => s.sourceId === source && s.choiceId === choice));

  function historicalConflict(id: string) {
    return scenario.history.sourceMemberships.some(row => row.sourceId === source && row.questionId === selected?.questionId && row.choiceId !== choice && row.members.includes(id));
  }

  function sourceMembers(members: readonly string[]) {
    if (!selected) return;
    edit(s => editScenario(s, n => {
      n.history.sourceMemberships = [...n.history.sourceMemberships.filter(row => !(row.sourceId === source && row.choiceId === choice)),
        { sourceId: source, questionId: selected!.questionId, choiceId: choice, members: [...members], provenance: 'Dichiarazione utente; conteggi originali invariati' }];
    }, assets.context));
  }

  function fraction(id: string, value: string) {
    if (!selected) return;
    edit(s => editScenario(s, n => {
      let row = n.modelSettings.M01.compositions.find(item => item.sourceId === source && item.choiceId === choice);
      if (!row) {
        row = { sourceId: source, questionId: selected!.questionId, choiceId: choice, fractions: {}, provenance: 'Composizione dichiarata, non conteggi osservati', proxy: false };
        n.modelSettings.M01.compositions.push(row);
      }
      if (value.trim() === '') delete row.fractions[id]; else row.fractions[id] = Number(value) / 100;
    }, assets.context));
  }
</script>

<label data-field>Fonte<select bind:value={source} onchange={() => choice = ''}><option value="">Scegli fonte</option>{#each sources as id (id)}<option value={id}>{id}</option>{/each}</select></label>
<label data-field>Opzione<select bind:value={choice}><option value="">Scegli opzione</option>{#each assets.sources.filter(row => row.sourceId === source) as row (row.choiceId)}<option value={row.choiceId}>{row.name}</option>{/each}</select></label>
{#if selected}
  {#if selected.other}<p>“Altri” è il complemento delle opzioni offerte; i membri non sono modificabili.</p>
  {:else}
    {@const members = declaration?.members ?? selected.members}
    {#each members as id (id)}
      {@const name = assets.components.find(c => c.id === id)?.name ?? id}
      <p>
        {name}
        <button onclick={() => sourceMembers(members.filter(c => c !== id))}>
          Rimuovi membro {name}
        </button>
      </p>
    {/each}
    <label data-field>Aggiungi membro storico<select value="" onchange={e => { if (e.currentTarget.value) sourceMembers([...members, e.currentTarget.value]); }}>
      <option value="">Scegli componente</option>
      {#each assets.components.filter(c => !members.includes(c.id)) as component (component.id)}<option value={component.id} disabled={historicalConflict(component.id)}>{component.name}{historicalConflict(component.id) ? ' — usato in altra opzione della fonte' : ''}</option>{/each}
    </select></label>
    <p>Provenienza: {declaration?.provenance ?? 'Fonte originale vincolata'}</p>
    <button onclick={() => edit(s => editScenario(s, n => { n.history.sourceMemberships = n.history.sourceMemberships.filter(row => !(row.sourceId === source && row.choiceId === choice)); }, assets.context))}>Ripristina membri della fonte</button>
    {#if capabilities(scenario).generator.sourceCompositions}
      <p>Composizione M01: frazioni percentuali, somma richiesta 100%. Non sono conteggi osservati. Totale: {Object.values(composition?.fractions ?? {}).reduce((a, b) => a + b, 0) * 100}%.</p>
      {#each [...new Set([...members, ...Object.keys(composition?.fractions ?? {})])] as id (id)}
        <label data-field>Frazione {id} (%)<input type="number" min="0" max="100" step="any" value={composition?.fractions[id] === undefined ? '' : composition.fractions[id] * 100} onchange={e => fraction(id, e.currentTarget.value)} /></label>
      {/each}
      {#if composition}
        <label data-field>Provenienza composizione<input value={composition.provenance} onchange={e => edit(s => editScenario(s, n => { n.modelSettings.M01.compositions.find(row => row.sourceId === source && row.choiceId === choice)!.provenance = e.currentTarget.value; }))} /></label>
        <button onclick={() => edit(s => editScenario(s, n => { n.modelSettings.M01.compositions = n.modelSettings.M01.compositions.filter(row => !(row.sourceId === source && row.choiceId === choice)); }, assets.context))}>Rimuovi composizione esplicita</button>
        <p>Senza composizione esplicita, M01 usa l’allocazione uguale tra i membri dichiarati; non sono conteggi osservati.</p>
      {/if}
    {/if}
  {/if}
{/if}

<style>
  input[type=number] { inline-size: 8rem; }
  @media (width <= 650px) {
    input[type=number] { inline-size: 100%; }
  }
</style>
