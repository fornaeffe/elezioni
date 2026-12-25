import { onDestroy } from 'svelte';
import type { DiagnosticGroupCounts } from '../core/diagnostic-messages';
import { errorMessage } from '../core/operation-error';

export function createMessageQuery<Args extends unknown[], Data extends { severityCounts: DiagnosticGroupCounts }>(
  load: (...args: Args) => Promise<Data>,
) {
  let data = $state<Data>();
  let severityCounts = $state<DiagnosticGroupCounts>();
  let loading = $state(false);
  let error = $state<string>();
  let sequence = 0;

  onDestroy(() => { sequence++; });

  async function run(...args: Args) {
    const request = ++sequence;
    loading = true;
    error = undefined;
    try {
      const response = await load(...args);
      if (request !== sequence) return;
      data = response;
      severityCounts ??= response.severityCounts;
    } catch (cause) {
      if (request === sequence) error = errorMessage(cause);
    } finally {
      if (request === sequence) loading = false;
    }
  }

  return {
    get data() { return data; },
    get severityCounts() { return severityCounts; },
    get loading() { return loading; },
    get error() { return error; },
    run,
  };
}
