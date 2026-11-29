import { createContext, onMount } from 'svelte';
import { SvelteMap } from 'svelte/reactivity';
import type { ErrorDiagnostic } from './core/operation-error';

type StatusContent = { label: string; detail?: string; cancel?: () => void; retry?: () => void };
export type StatusError = StatusContent & { state: 'error'; diagnostics: readonly Pick<ErrorDiagnostic, 'code' | 'message'>[] };
export type StatusEntry = (StatusContent & { state: 'ready' | 'working' }) | StatusError;
// Readers return the same error object for the lifetime of a failure.
type StatusReader = () => StatusEntry | null | undefined;

export class AppStatusRegistry {
  #sources = new SvelteMap<StatusReader, StatusError | null>();

  readonly entries = $derived.by(() => {
    const entries: { read: StatusReader; entry: StatusEntry }[] = [];
    for (const [read, dismissed] of this.#sources) {
      const entry = read();
      if (entry && entry !== dismissed) entries.push({ read, entry });
    }
    return entries;
  });

  register(read: StatusReader) {
    this.#sources.set(read, null);
    return () => { this.#sources.delete(read); };
  }

  dismiss(read: StatusReader, error: StatusError) {
    if (this.#sources.has(read)) this.#sources.set(read, error);
  }
}

const [getAppStatus, setAppStatus] = createContext<AppStatusRegistry>();

export function provideAppStatus() {
  return setAppStatus(new AppStatusRegistry());
}

export function useAppStatus(...readers: StatusReader[]) {
  const registry = getAppStatus();
  const registrations = new Set<() => void>();
  let mounted = false;

  function register(read: StatusReader) {
    const remove = registry.register(read);
    function finish() {
      registrations.delete(finish);
      remove();
    }
    registrations.add(finish);
    return finish;
  }

  onMount(() => {
    mounted = true;
    for (const read of readers) register(read);
    return () => {
      mounted = false;
      for (const finish of registrations) finish();
    };
  });

  function startActivity(label: string) {
    let detail = $state<string>();
    const finish = mounted ? register(() => ({ state: 'working', label, detail })) : () => {};
    return { finish, progress: (value: string) => { detail = value; } };
  }
  return { startActivity };
}
