<script lang="ts">
  import type { StoredResult } from '../../src/lib/core/result-store';
  import type { ResultServiceClient } from '../../src/lib/core/result-service-client';
  import { aggregateMajority, type MajorityCatalogue } from '../../src/lib/politics/majority';
  import type { StatisticsOverview } from '../../src/lib/results/statistics';
  import { run as resultFixture } from '../../src/lib/politics/files/files.fixture';
  import PoliticsSessionResults from '../../src/lib/politics/PoliticsSessionResults.svelte';

  type Fields = Parameters<ResultServiceClient['call']>[1];
  const calls: (Fields & { action: string; via: string })[] = [];
  Object.assign(window, { sessionCalls: calls });
  const pending = new URLSearchParams(location.search).has('pending');
  let resolveSuggestions: (() => void) | undefined;
  const catalogue: MajorityCatalogue = {
    requested: 10, chambers: ['camera', 'senato'], seats: { camera: 392, senato: 196 },
    coalitions: [], units: [{ id: 'list:a', name: 'Lista di prova', kind: 'list', coalition: null, means: { camera: 0, senato: 0 }, minimum: false }],
  };
  function makeClient(via: string): ResultServiceClient {
    return { call: async (action: string, fields: Fields) => {
      calls.push({ action, via, ...fields });
      // Keep RPC responses asynchronous, like the worker boundary.
      await new Promise(resolve => setTimeout(resolve, 0));
      switch (action) {
        case 'statistics':
          return { requested: 10, saved: 2, legacy: false, series: [], colleges: [] } satisfies StatisticsOverview;
        case 'statistics-endowments': return { colleges: [], bonusSlates: [] };
        case 'statistics-bonus': return [];
        case 'statistics-majority': return fields.majorityUnits
          ? aggregateMajority(catalogue, fields.majorityUnits, () => ({ exact: 0, confirmed: 0 })) : catalogue;
        case 'statistics-majority-suggestions':
          if (pending) await new Promise<void>(resolve => { resolveSuggestions = resolve; });
          return { catalogue, results: [], conservative: false };
        case 'statistics-majority-cancel': return null;
        default: throw new Error(`Unexpected RPC: ${action}`);
      }
    } } as unknown as ResultServiceClient;
  }
  function makeRecord(id: string): StoredResult {
    const run = resultFixture();
    const result = { ...run.result, warnings: [], tables: [] };
    return { id, owner: `${id}-owner`, scenario: run.executedScenario, exports: [], result,
      politics: { run: { ...run, result }, checkpoint: null } };
  }
  const nextClient = makeClient('new-client');
  // Match CommonPoliticsWorkspace's plain controller and revision-driven view.
  // A directly reactive record can retain its old value during teardown and hide the bug.
  const controller: { viewed: StoredResult | null; client: ResultServiceClient } = {
    viewed: makeRecord('old'), client: makeClient('old-client'),
  };
  let revision = $state(0);
  const view = $derived.by(() => { revision; return { viewed: controller.viewed, client: controller.client }; });
  function show(record: StoredResult | null) {
    controller.viewed = record;
    controller.client = nextClient;
    revision++;
  }
</script>

<button onclick={() => show(null)}>Azzera sessione</button>
<button onclick={() => show(makeRecord('new'))}>Mostra nuova sessione</button>
<button onclick={() => resolveSuggestions?.()}>Completa ricerca precedente</button>
{#if view.viewed?.politics}
  {@const record = view.viewed}
  {#key `${record.id}:${record.result.completedSimulations}:${record.result.storage?.state}`}
    <PoliticsSessionResults {record} client={view.client} />
  {/key}
{/if}
