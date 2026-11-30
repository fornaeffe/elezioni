<script lang="ts">
  import { Trash2 } from '@lucide/svelte';
  import { tick } from 'svelte';
  import { historicalComponents } from '../scenario/effective';
  import FieldWithHelp from '$lib/ui/FieldWithHelp.svelte';
  import Dialog from '$lib/ui/Dialog.svelte';
  import { MIN_POOL_MEMBERS, type PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';
  import FutureListsMembershipsEditor from './FutureListsMembershipsEditor.svelte';
  import HistoricalSourceMembershipsEditor from './HistoricalSourceMembershipsEditor.svelte';
  import PoolMembersEditor from './PoolMembersEditor.svelte';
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
  let historicalNames = $derived(new Map(historical.map(c => [c.id, c.name])));
  let pooledMembers = $derived(new Set(scenario.history.pooling.flatMap(p => p.members)));
  let poolOptions = $derived(historical.filter(c => !pooledMembers.has(c.id)).map(c => ({ value: c.id, label: c.name })));
  let poolDraft = $state<{ name: string; members: string[] } | null>(null);
  let canCreatePool = $derived(!!poolDraft?.name.trim() && poolDraft.members.length >= MIN_POOL_MEMBERS);
  let openPools = $state<Record<string, boolean>>({});
  let createPoolDialog = $state<HTMLDialogElement>();
  let componentId = $state('');
  let components = $derived(capabilities(scenario).generator.id === 'M02' ? scenario.newComponents : [...new Map([
    ...scenario.subjects.components, ...scenario.history.pooling.map(p => ({ id: p.id, name: p.id })), ...scenario.newComponents
  ].map(c => [c.id, c])).values()]);
  let selectedComponent = $derived(components.find(c => c.id === componentId));
  let component = $derived(scenario.newComponents.find(c => c.id === componentId));
  function fallback(key: 'geographicLogProfile' | 'profileSd' | 'localInnovationSd' | 'nationalInnovationSd' | 'provenance', value: string) {
    edit(s => editScenario(s, n => { const row = n.newComponents.find(c => c.id === componentId)!; if (key === 'provenance') row.fallback.M02[key] = value; else row.fallback.M02[key] = Number(value); }));
  }
  async function openPoolForm() {
    poolDraft = { name: '', members: [] };
    await tick();
    createPoolDialog?.showModal();
  }
  function createPool() {
    if (!poolDraft || !canCreatePool) return;
    const { name, members } = poolDraft;
    const id = `pool-${crypto.randomUUID()}`;
    const applied = edit(s => editScenario(s, n => {
      n.history.pooling.push({ id, members: [...members] });
      n.subjects.components.push({ id, name, support: 'fitted' });
    }, assets.context));
    if (applied) {
      openPools[id] = true;
      createPoolDialog?.close();
    }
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
      group.members = group.members.filter(id => id !== memberId);
    }, assets.context));
  }
  function addPoolMember(poolId: string, memberId: string) {
    return edit(s => editScenario(s, n => {
      const group = n.history.pooling.find(p => p.id === poolId)!;
      group.members.push(memberId);
    }, assets.context));
  }
</script>
<LazySection title="Componenti delle liste future"><FutureListsMembershipsEditor {scenario} {assets} {edit} /></LazySection>
<LazySection title="Componenti delle fonti storiche"><HistoricalSourceMembershipsEditor {scenario} {assets} {edit} /></LazySection>
{#if capabilities(scenario).generator.pooling}
  <LazySection title={`Raggruppamento dei componenti · ${scenario.history.pooling.length} dichiarazioni`}>
    <p>Seleziona componenti originali interi. Il raggruppamento definisce la base identificabile; non divide né inventa conteggi. Le frazioni M01 e le appartenenze future restano distinte.</p>
    <button type="button" onclick={openPoolForm}>Crea raggruppamento</button>
    {#each scenario.history.pooling as group (group.id)}
      <LazySection title={`${scenario.subjects.components.find(c => c.id === group.id)?.name ?? group.id} · ${group.members.length} componenti`} bind:open={openPools[group.id]}>
        <PoolMembersEditor members={group.members} names={historicalNames} options={poolOptions} minimumMembers={MIN_POOL_MEMBERS}
          onAdd={id => addPoolMember(group.id, id)} onRemove={id => removePoolMember(group.id, id)} />
        <button type="button" data-variant="danger" onclick={() => removePool(group.id)}><Trash2 size={16} aria-hidden="true" /> Rimuovi raggruppamento</button>
      </LazySection>
    {/each}
  </LazySection>
  <Dialog bind:element={createPoolDialog} title="Crea raggruppamento" onclose={() => poolDraft = null} --dialog-width="36rem">
    {#if poolDraft}
      {@const draft = poolDraft}
      <form id={poolFormId} onsubmit={e => { e.preventDefault(); createPool(); }}>
        <label data-field>Nome raggruppamento<input bind:value={draft.name} /></label>
        <p>Seleziona almeno due componenti.</p>
        <PoolMembersEditor members={draft.members} names={historicalNames} options={poolOptions}
          onAdd={id => { draft.members.push(id); return true; }}
          onRemove={id => draft.members = draft.members.filter(member => member !== id)} />
      </form>
    {/if}
    {#snippet actions()}
      <button type="button" onclick={() => createPoolDialog?.close()}>Annulla</button>
      <button type="submit" form={poolFormId} disabled={!canCreatePool}>Crea raggruppamento</button>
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
  input[type=number] { inline-size: 8rem; }
  @media (width <= 650px) { input[type=number] { inline-size: 100%; } }
</style>
<LazySection title="Elettorato · dati in sola lettura">
  <p>Fonte vincolata: {scenario.data.electorate.version}. Data: {assets.electorate.targets[0]?.date} · età minima {assets.electorate.minimumAge} anni.</p>
  <p>Camera: {assets.electorate.targets.reduce((n, t) => n + t.camera, 0).toLocaleString('it')}; Senato: {assets.electorate.targets.reduce((n, t) => n + t.senato, 0).toLocaleString('it')}.</p>
  {#each [...new Set(assets.electorate.targets.map(t => t.provenance))] as provenance (provenance)}<p>{provenance}</p>{/each}
  {#each scenario.provenance.assumptions as assumption (assumption)}<p>{assumption}</p>{/each}
</LazySection>
