<script lang="ts">
  import { Plus, Trash2 } from '@lucide/svelte';
  import { historicalComponents } from '../scenario/effective';
  import FieldWithHelp from '$lib/ui/FieldWithHelp.svelte';
  import Dialog from '$lib/ui/Dialog.svelte';
  import SearchCombobox from '$lib/ui/SearchCombobox.svelte';
  import type { PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';
  import FutureListsMembershipsEditor from './FutureListsMembershipsEditor.svelte';
  import HistoricalSourceMembershipsEditor from './HistoricalSourceMembershipsEditor.svelte';
  import ReferencesEditor from './ReferencesEditor.svelte';

  const fallbackFields = [
    { key: 'geographicLogProfile', label: 'Profilo geografico (log-rapporto)',
      help: 'Correzione al peso del componente in ciascun comune rispetto al suo peso nazionale, espressa come log-rapporto. Per un componente senza storico si usa lo stesso valore in tutti i comuni. Zero lascia invariato il peso prima della normalizzazione locale.' },
    { key: 'profileSd', label: 'SD profilo (log-rapporto)',
      help: 'Deviazione standard che esprime l’incertezza sul profilo geografico del componente alla data di riferimento. Valori più alti permettono maggiore variabilità tra i profili di partenza simulati.' },
    { key: 'localInnovationSd', label: 'SD innovazione locale (log-rapporto)',
      help: 'Deviazione standard delle variazioni comunali del sostegno al componente dalla data di riferimento all’elezione. Valori più alti consentono ai comuni di discostarsi maggiormente dall’andamento nazionale.' },
    { key: 'nationalInnovationSd', label: 'SD innovazione nazionale (log-rapporto)',
      help: 'Deviazione standard delle variazioni nazionali del sostegno al componente dalla data di riferimento all’elezione. Valori più alti consentono uno spostamento comune a tutti i comuni più ampio.' }
  ] as const;
  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  const fallbackId = $props.id();
  const poolFormId = `${fallbackId}-pool-form`;
  let historical = $derived(historicalComponents(scenario));
  let poolName = $state(''), poolMembers = $state<string[]>([]), query = $state('');
  let createPoolDialog = $state<HTMLDialogElement>();
  let poolAdditions = $state<Record<string, string>>({});
  let componentId = $state('');
  let components = $derived(capabilities(scenario).generator.id === 'M02' ? scenario.newComponents : [...new Map([
    ...scenario.subjects.components, ...scenario.history.pooling.map(p => ({ id: p.id, name: p.id })), ...scenario.newComponents
  ].map(c => [c.id, c])).values()]);
  let selectedComponent = $derived(components.find(c => c.id === componentId));
  let component = $derived(scenario.newComponents.find(c => c.id === componentId));
  function fallback(key: 'geographicLogProfile' | 'profileSd' | 'localInnovationSd' | 'nationalInnovationSd' | 'provenance', value: string) {
    edit(s => editScenario(s, n => { const row = n.newComponents.find(c => c.id === componentId)!; if (key === 'provenance') row.fallback.M02[key] = value; else row.fallback.M02[key] = Number(value); }));
  }
  function openPoolForm() {
    poolName = ''; poolMembers = []; query = '';
    createPoolDialog?.showModal();
  }
  function finishPoolForm() {
    poolName = ''; poolMembers = []; query = '';
  }
  function pool() {
    if (!poolName.trim() || poolMembers.length < 2) return;
    const applied = edit(s => editScenario(s, n => {
      const id = `pool-${crypto.randomUUID()}`;
      n.history.pooling.push({ id, members: [...poolMembers] });
      n.subjects.components.push({ id, name: poolName, support: 'fitted' });
    }, assets.context));
    if (applied) createPoolDialog?.close();
  }
  function removePool(id: string) {
    edit(s => {
      if (s.memberships.some(m => m.camera.includes(id) || m.senato.includes(id)) || s.references.some(r => r.subject.kind === 'component' && r.subject.id === id))
        throw new Error('Rimuovi prima le appartenenze future e i riferimenti del raggruppamento. Non è possibile distribuire automaticamente il suo supporto.');
      return editScenario(s, n => { n.history.pooling = n.history.pooling.filter(p => p.id !== id); n.subjects.components = n.subjects.components.filter(c => c.id !== id); }, assets.context);
    });
  }
  function removePoolMember(poolId: string, memberId: string) {
    edit(s => editScenario(s, n => {
      const group = n.history.pooling.find(p => p.id === poolId)!;
      if (group.members.length <= 2) return;
      group.members = group.members.filter(id => id !== memberId);
    }, assets.context));
  }
  function addPoolMember(poolId: string) {
    const memberId = poolAdditions[poolId];
    if (!memberId || scenario.history.pooling.some(group => group.members.includes(memberId))) return;
    if (edit(s => editScenario(s, n => {
      const group = n.history.pooling.find(p => p.id === poolId)!;
      if (!group.members.includes(memberId)) group.members.push(memberId);
    }, assets.context))) {
      poolAdditions[poolId] = '';
    }
  }
</script>
<LazySection title="Componenti delle liste future"><FutureListsMembershipsEditor {scenario} {assets} {edit} /></LazySection>
<LazySection title="Componenti delle fonti storiche"><HistoricalSourceMembershipsEditor {scenario} {assets} {edit} /></LazySection>
{#if capabilities(scenario).generator.pooling}
  <LazySection title={`Raggruppamento dei componenti · ${scenario.history.pooling.length} dichiarazioni`}>
    <p>Seleziona componenti originali interi. Il raggruppamento definisce la base identificabile; non divide né inventa conteggi. Le frazioni M01 e le appartenenze future restano distinte.</p>
    <button type="button" onclick={openPoolForm}>Crea raggruppamento</button>
    {#each scenario.history.pooling as group (group.id)}
      <LazySection title={`${scenario.subjects.components.find(c => c.id === group.id)?.name ?? group.id} · ${group.members.length} componenti`}>
        <ul class="pool-members">
          {#each group.members as id (id)}
            {@const name = historical.find(c => c.id === id)?.name ?? id}
            <li class="pool-member-row">
              <span>{name}</span>
              <button class="remove-component" type="button" data-variant="danger" aria-label={`Rimuovi ${name} dal raggruppamento`} title={group.members.length > 2 ? `Rimuovi ${name} dal raggruppamento` : 'Un raggruppamento deve mantenere almeno due componenti'} disabled={group.members.length <= 2} onclick={() => removePoolMember(group.id, id)}><Trash2 size={16} aria-hidden="true" /></button>
            </li>
          {/each}
          <div class="pool-add-row">
            <SearchCombobox label="Aggiungi componente al raggruppamento" value={poolAdditions[group.id] ?? ''}
              options={historical.filter(c => !scenario.history.pooling.some(p => p.members.includes(c.id))).map(c => ({ value: c.id, label: c.name }))}
              onValueChange={value => poolAdditions[group.id] = value} />
            <button type="button" aria-label="Aggiungi componente al raggruppamento" title="Aggiungi componente al raggruppamento" disabled={!poolAdditions[group.id]} onclick={() => addPoolMember(group.id)}><Plus size={16} aria-hidden="true" /></button>
          </div>
        </ul>
        <button type="button" data-variant="danger" onclick={() => removePool(group.id)}><Trash2 size={16} aria-hidden="true" /> Rimuovi raggruppamento</button>
      </LazySection>
    {/each}
  </LazySection>
  <Dialog bind:element={createPoolDialog} title="Crea raggruppamento" onclose={finishPoolForm} --dialog-width="36rem">
    <form id={poolFormId} onsubmit={e => { e.preventDefault(); pool(); }}>
      <label data-field>Nome raggruppamento<input bind:value={poolName} /></label>
      <label data-field>Cerca componente originale<input type="search" bind:value={query} /></label>
      <div class="bounded-list">
        {#each historical.filter(c => c.name.toLocaleLowerCase('it').includes(query.toLocaleLowerCase('it'))) as c (c.id)}
          {@const used = scenario.history.pooling.some(p => p.members.includes(c.id))}
          <label data-field><input type="checkbox" disabled={used} checked={poolMembers.includes(c.id)} onchange={e => poolMembers = e.currentTarget.checked ? [...poolMembers, c.id] : poolMembers.filter(id => id !== c.id)} />{c.name}{used ? ' · già raggruppato' : ''}</label>
        {:else}<p>Nessun componente corrisponde alla ricerca.</p>{/each}
      </div>
      <p>Nuova base: {poolMembers.join(', ') || 'Nessun componente selezionato'}</p>
    </form>
    {#snippet actions()}
      <button type="button" onclick={() => createPoolDialog?.close()}>Annulla</button>
      <button type="submit" form={poolFormId} disabled={!poolName.trim() || poolMembers.length < 2}>Crea raggruppamento</button>
    {/snippet}
  </Dialog>
{/if}
<LazySection title="Ipotesi senza storico e riferimenti dei componenti">
  <label data-field>Componente<select value={selectedComponent?.id ?? ''} onchange={e => componentId = e.currentTarget.value}><option value="">Scegli componente</option>{#each components as c (c.id)}<option value={c.id}>{c.name}</option>{/each}</select></label>
  {#if component}
    <p>Componente proprio: attivo solo nelle camere dove la lista non ha membri storici. Le ipotesi restano salvate quando inattivo.</p>
    {#if capabilities(scenario).generator.id === 'M02'}
      {#each fallbackFields as { key, label, help } (key)}
        {@const id = `${fallbackId}-${key}`}
        <FieldWithHelp {id} {label} {help}>
          <input {id} type="number" min={key === 'geographicLogProfile' ? undefined : 0} step="any" value={component.fallback.M02[key]} onchange={e => fallback(key, e.currentTarget.value)} />
        </FieldWithHelp>
      {/each}
      <label data-field>Provenienza ipotesi M02<input value={component.fallback.M02.provenance} onchange={e => fallback('provenance', e.currentTarget.value)} /></label>
    {:else}<p>M01 usa il profilo regionale o, in assenza, l’allocazione uguale tra liste. I parametri M02 salvati non hanno effetto su M01. Provenienza: {component.fallback.M01.provenance}</p>{/if}
    <label data-field>Assunzioni di supporto<input value={component.support} onchange={e => edit(s => editScenario(s, n => { n.newComponents.find(c => c.id === componentId)!.support = e.currentTarget.value; }))} /></label>
  {/if}
  {#if selectedComponent}<ReferencesEditor {scenario} target={{ kind: 'component', id: selectedComponent.id }} label="Riferimento componente" {assets} {edit} />{/if}
</LazySection>

<style>
  .pool-members { display: grid; gap: var(--space-1); max-inline-size: 38rem; margin: 0 0 var(--space-2); padding: 0; list-style: none; }
  .pool-member-row { display: grid; grid-template-columns: minmax(0, 1fr) 1.75rem; align-items: center; gap: var(--space-2); padding-inline: var(--space-2); border-radius: var(--radius-control); transition: background-color 120ms ease; }
  .pool-member-row:hover, .pool-member-row:focus-within { background: var(--color-background-hover); }
  .pool-add-row { display: flex; align-items: end; gap: var(--space-1); margin-block-end: var(--space-2); }
  .pool-add-row :global([data-field]) { flex: 1; min-inline-size: 0; }
  .remove-component { inline-size: 1.75rem; block-size: 1.75rem; flex: 0 0 auto; justify-content: center; padding: 0; }
  .bounded-list { max-block-size: 18rem; overflow: auto; }
  .bounded-list label { display: flex; }
  input[type=number] { inline-size: 8rem; }
  @media (width <= 650px) { input[type=number] { inline-size: 100%; } }
</style>
<LazySection title="Elettorato · dati in sola lettura">
  <p>Fonte vincolata: {scenario.data.electorate.version}. Data: {assets.electorate.targets[0]?.date} · età minima {assets.electorate.minimumAge} anni.</p>
  <p>Camera: {assets.electorate.targets.reduce((n, t) => n + t.camera, 0).toLocaleString('it')}; Senato: {assets.electorate.targets.reduce((n, t) => n + t.senato, 0).toLocaleString('it')}.</p>
  {#each [...new Set(assets.electorate.targets.map(t => t.provenance))] as provenance (provenance)}<p>{provenance}</p>{/each}
  {#each scenario.provenance.assumptions as assumption (assumption)}<p>{assumption}</p>{/each}
</LazySection>
