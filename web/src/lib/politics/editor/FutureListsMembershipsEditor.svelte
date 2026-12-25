<script lang="ts">
  import { historicalComponents } from '../scenario/effective';
  import { LockKeyhole, Plus, Trash2 } from '@lucide/svelte';
  import type { PoliticsScenario, Chamber } from '../scenario/schema';
  import { chambers } from '../scenario/schema';
  import { setMembers, setMembershipLock } from '../scenario/edits';
  import type { EditorAssets } from './assets';
  import type { ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';

  let { scenario, assets, edit, listId = null }: { scenario: PoliticsScenario; assets: EditorAssets; edit: ApplyEdit; listId?: string | null } = $props();
  let historical = $derived(historicalComponents(scenario));
  let search = $state('');
  let additions = $state<Record<string, string>>({});
  let options = $derived([...historical.filter(c => !scenario.history.pooling.some(p => p.members.includes(c.id))), ...scenario.history.pooling.map(p => ({ id: p.id, name: scenario.subjects.components.find(c => c.id === p.id)?.name ?? p.id }))]);

  function conflict(listId: string, chamber: Chamber, id: string) {
    const membership = scenario.memberships.find(m => m.listId === listId)!;
    return scenario.memberships.some(other => other.listId !== listId && (other[chamber].includes(id) || membership.locked && other.senato.includes(id)));
  }
</script>
<p>
  Al fine di usare i risultati delle precedenti elezioni e dei sondaggi passati,
  è necessario collegare le liste delle passate elezioni (e le opzioni presentate
  nei sondaggi) alle liste dell'elezione futura. A questo scopo immaginiamo che 
  esistano componenti politiche stabili; ogni componente a ciascuna elezione può
  presentarsi con una sua lista, oppure in una lista condivisa insieme ad altre
  componenti, oppure non presentarsi; in ciascun sondaggio ogni opzione può rappresentare
  una sola componente, oppure più componenti riunite insieme. E' quindi necessario,
  per ciascuna lista passata e futura e per ciascuna opzione di ciascun sondaggio,
  indicare quali componenti ne fanno parte. Il modello di generazione voti si occuperà
  poi, sulla base di questi dati, di stimare i voti delle liste future in base ai
  risultati passati di liste e opzioni, collegandole in base alle componenti in comune.
</p>
{#if !listId}<label data-field>Cerca lista<input type="search" bind:value={search} /></label>{/if}
{#each scenario.memberships.filter(m => (!listId || m.listId === listId) && scenario.subjects.lists.find(l => l.id === m.listId)?.name.toLocaleLowerCase('it').includes(search.toLocaleLowerCase('it'))) as membership (membership.listId)}
  <LazySection title={`${scenario.subjects.lists.find(l => l.id === membership.listId)?.name} · Camera ${membership.camera.length}, Senato ${membership.senato.length}`}>
    <p>Ricollegare sostituisce interamente Senato con Camera, anche se vuota. I conflitti bloccano l’intera modifica.</p>
    <div class="chamber-grid">
      {#each chambers as chamber (chamber)}
        {@const locked = membership.locked && chamber === 'senato'}
        <fieldset class={chamber} disabled={locked}><legend>{chamber === 'camera' ? 'Camera' : 'Senato'}{locked ? ' · eredita Camera' : ''}</legend>
          {#each membership[chamber] as id (id)}
            {@const componentName = options.find(c => c.id === id)?.name ?? id}
            <div class="component-row"><span>{componentName}</span><button class="remove-component" type="button" data-variant="danger" aria-label={`Rimuovi componente ${componentName}`} title={`Rimuovi componente ${componentName}`} onclick={() => edit(s => setMembers(s, membership.listId, chamber, membership[chamber].filter(c => c !== id), assets.context))}><Trash2 size={16} aria-hidden="true" /></button></div>
          {/each}
          {#if !membership[chamber].length}<p>Nessun membro storico: attivo il componente proprio con ipotesi salvate.</p>{/if}
          <div class="add-component-row">
            <label class="add-component-field">Aggiungi componente {chamber}<select value={additions[`${membership.listId}:${chamber}`] ?? ''} onchange={e => additions[`${membership.listId}:${chamber}`] = e.currentTarget.value}>
              <option value="">Scegli componente</option>
              {#each options.filter(c => !membership[chamber].includes(c.id)) as component (component.id)}
                {@const used = conflict(membership.listId, chamber, component.id)}
                <option value={component.id} disabled={used}>{component.name}{used ? ' — appartiene a un’altra lista nella camera' : ''}</option>
              {/each}
            </select></label>
            <button class="add-component-button" type="button" aria-label={`Conferma aggiunta ${chamber}`} title={`Conferma aggiunta ${chamber}`} disabled={!additions[`${membership.listId}:${chamber}`]} onclick={() => { const id = additions[`${membership.listId}:${chamber}`]; edit(s => setMembers(s, membership.listId, chamber, [...membership[chamber], id], assets.context)); additions[`${membership.listId}:${chamber}`] = ''; }}><Plus size={16} aria-hidden="true" /></button>
          </div>
        </fieldset>
        {#if chamber === 'camera'}
          <label class="membership-lock" title="Collega Camera e Senato">
            <input type="checkbox" role="switch" aria-label="Collega Camera e Senato" checked={membership.locked} onchange={e => edit(s => setMembershipLock(s, membership.listId, e.currentTarget.checked, assets.context))} />
            <span class="lock-switch"><LockKeyhole size={18} aria-hidden="true" /></span>
          </label>
        {/if}
      {/each}
    </div>
  </LazySection>
{/each}

<style>
  .chamber-grid { display: grid; grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr); align-items: start; gap: var(--space-3); }
  .chamber-grid .camera { grid-column: 1; }
  .chamber-grid .senato { grid-column: 3; }
  .membership-lock { position: relative; display: inline-flex; grid-column: 2; align-self: center; cursor: pointer; }
  .membership-lock input { position: absolute; inline-size: 1px; block-size: 1px; opacity: 0; }
  .lock-switch { display: inline-flex; inline-size: 2.5rem; block-size: 1.75rem; align-items: center; justify-content: center; border: 1px solid var(--color-border); border-radius: 999px; color: var(--color-text-muted); background: var(--color-surface); transition: background-color 120ms ease, color 120ms ease; }
  .membership-lock input:checked + .lock-switch { color: var(--color-on-accent); background: var(--color-accent); }
  .membership-lock input:focus-visible + .lock-switch { outline: 2px solid var(--color-focus); outline-offset: 2px; }
  .component-row { display: flex; align-items: center; gap: var(--space-2); }
  .add-component-row { --add-control-size: 2.5rem; display: flex; align-items: end; gap: var(--space-1); }
  .add-component-field { display: flex; flex: 1; flex-direction: column; gap: var(--space-1); min-inline-size: 0; }
  .add-component-field select { inline-size: 100%; min-inline-size: 0; block-size: var(--add-control-size); }
  .add-component-button { display: inline-flex; flex: 0 0 var(--add-control-size); align-items: center; justify-content: center; inline-size: var(--add-control-size); block-size: var(--add-control-size); padding: 0; }
  .remove-component { inline-size: 1.75rem; block-size: 1.75rem; justify-content: center; padding: 0; }
  fieldset {
    min-inline-size: 0;
    margin: 0;
    padding: var(--space-2);
    border: 1px solid var(--color-border);
    border-radius: var(--radius-control);
  }
  @media (width <= 650px) {
    .chamber-grid { grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr); gap: var(--space-2); }
    .chamber-grid fieldset { grid-column: 1 / -1; }
    .chamber-grid .membership-lock { grid-column: 1 / -1; justify-self: center; }
  }
</style>
