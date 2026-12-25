<script lang="ts">
  import { Trash2 } from '@lucide/svelte';
  import { tick } from 'svelte';
  import { historicalComponents } from '../scenario/effective';
  import Dialog from '$lib/ui/Dialog.svelte';
  import { MIN_POOL_MEMBERS, type PoliticsScenario } from '../scenario/schema';
  import { capabilities } from '../scenario/registry';
  import type { EditorAssets } from './assets';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';
  import FutureListsMembershipsEditor from './FutureListsMembershipsEditor.svelte';
  import HistoricalSourceMembershipsEditor from './HistoricalSourceMembershipsEditor.svelte';
  import PoolMembersEditor from './PoolMembersEditor.svelte';
  import ComponentsEditor from './ComponentsEditor.svelte';
  let { scenario, assets, edit }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit } = $props();
  const poolFormId = $props.id();
  let historical = $derived(historicalComponents(scenario));
  let historicalNames = $derived(new Map(historical.map(c => [c.id, c.name])));
  let pooledMembers = $derived(new Set(scenario.history.pooling.flatMap(p => p.members)));
  let poolOptions = $derived(historical.filter(c => !pooledMembers.has(c.id)).map(c => ({ value: c.id, label: c.name })));
  let poolDraft = $state<{ name: string; members: string[] } | null>(null);
  let canCreatePool = $derived(!!poolDraft?.name.trim() && poolDraft.members.length >= MIN_POOL_MEMBERS);
  let openPools = $state<Record<string, boolean>>({});
  let createPoolDialog = $state<HTMLDialogElement>();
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
    <p>Un raggruppamento di componenti storiche permette di avere un'unica componente
      per molte componenti storiche minori, non rappresentate o rappresentate
      sotto forma di altre liste alle future elezioni.
    </p>
    {#each scenario.history.pooling as group (group.id)}
      <LazySection title={`${scenario.subjects.components.find(c => c.id === group.id)?.name ?? group.id} · ${group.members.length} componenti`} bind:open={openPools[group.id]}>
        <PoolMembersEditor members={group.members} names={historicalNames} options={poolOptions} minimumMembers={MIN_POOL_MEMBERS}
          onAdd={id => addPoolMember(group.id, id)} onRemove={id => removePoolMember(group.id, id)} />
        <button type="button" data-variant="danger" onclick={() => removePool(group.id)}><Trash2 size={16} aria-hidden="true" /> Rimuovi raggruppamento</button>
      </LazySection>
    {/each}
    <button type="button" onclick={openPoolForm}>Crea raggruppamento</button>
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
<ComponentsEditor {scenario} {assets} {edit} />
<LazySection title="Elettorato · dati in sola lettura">
  <p>Fonte vincolata: {scenario.data.electorate.version}. Data: {assets.electorate.targets[0]?.date} · età minima {assets.electorate.minimumAge} anni.</p>
  <p>Camera: {assets.electorate.targets.reduce((n, t) => n + t.camera, 0).toLocaleString('it')}; Senato: {assets.electorate.targets.reduce((n, t) => n + t.senato, 0).toLocaleString('it')}.</p>
  {#each [...new Set(assets.electorate.targets.map(t => t.provenance))] as provenance (provenance)}<p>{provenance}</p>{/each}
  {#each scenario.provenance.assumptions as assumption (assumption)}<p>{assumption}</p>{/each}
</LazySection>
