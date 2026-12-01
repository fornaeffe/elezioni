<script lang="ts">
  import FieldWithHelp from '$lib/ui/FieldWithHelp.svelte';
  import { activeGenerator } from '../scenario/registry';
  import type { PoliticsScenario } from '../scenario/schema';
  import type { EditorAssets } from './assets';
  import { editorComponents } from './components';
  import { editScenario, type ApplyEdit } from './model';
  import LazySection from './LazySection.svelte';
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
  const idPrefix = $props.id();
  const model = $derived(activeGenerator(scenario).id);
  const components = $derived(editorComponents(scenario));

  function setFallback(id: string, key: typeof fallbackFields[number]['key'], value: string) {
    edit(s => editScenario(s, draft => {
      draft.newComponents.find(component => component.id === id)!.fallback.M02[key] = Number(value);
    }));
  }
</script>

<LazySection title="Componenti">
  {#each components as entry (entry.id)}
    {@const component = entry.component}
    <LazySection title={component ? `${entry.name} · Componente automatico` : entry.name}>
      {#if component && model === 'M02'}
        {#each fallbackFields.filter(({ key }) =>
          key === 'geographicLogProfile' || key === 'profileSd' && entry.profileUncertainty ||
          key === 'localInnovationSd' && entry.localInnovation || key === 'nationalInnovationSd' && entry.nationalInnovation
        ) as { key, label, help } (key)}
          {@const id = `${idPrefix}-${entry.id}-${key}`}
          <FieldWithHelp {id} {label} {help}>
            <input {id} type="number" min={key === 'geographicLogProfile' ? undefined : 0} step="any"
              value={component.fallback.M02[key]} onchange={event => setFallback(entry.id, key, event.currentTarget.value)} />
          </FieldWithHelp>
        {/each}
      {:else if component}
        <p>M01 usa il profilo regionale o, in assenza, l’allocazione uguale tra liste.</p>
      {/if}
      {#if entry.referenceChannels.length}
        <ReferencesEditor {scenario} target={{ kind: 'component', id: entry.id }} label="Riferimento componente"
          {assets} {edit} channels={entry.referenceChannels} />
      {:else if model === 'M02'}
        <p>Imposta le quote nelle liste che includono il componente.</p>
      {:else}
        <p>Il riferimento diretto è disponibile quando il componente è l’unico membro di una lista depositata.</p>
      {/if}
    </LazySection>
  {:else}
    <p>Nessun componente nelle liste depositate per il rinnovo selezionato.</p>
  {/each}
</LazySection>

<style>
  input { inline-size: 8rem; }
  @media (width <= 650px) { input { inline-size: 100%; } }
</style>
