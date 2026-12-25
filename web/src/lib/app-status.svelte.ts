import { createContext, onMount } from 'svelte';
import type { ErrorDiagnostic } from './core/operation-error';

type StatusContent = { label: string; detail?: string; cancel?: () => void; retry?: () => void };
export type StatusError = StatusContent & { state: 'error'; diagnostics: readonly Pick<ErrorDiagnostic, 'code' | 'message'>[] };
export type StatusEntry = (StatusContent & { state: 'ready' | 'working' }) | StatusError;
export interface AppStatusEntry {
  readonly id: string;
  readonly current: StatusEntry | null;
  dismiss?(error: StatusError): void;
}
export const [getAppStatus, setAppStatus] = createContext<AppStatusEntry[]>();

export function useAppStatus(...entries: AppStatusEntry[]) {
  const status = getAppStatus();
  const owned = new Set<string>();
  let mounted = false;

  function register(entry: AppStatusEntry) {
    status.push(entry);
    owned.add(entry.id);
  }

  function remove(id: string) {
    if (!owned.delete(id)) return;
    const index = status.findIndex(entry => entry.id === id);
    if (index !== -1) status.splice(index, 1);
  }

  onMount(() => {
    mounted = true;
    for (const entry of entries) register(entry);
    return () => {
      mounted = false;
      for (const id of owned) remove(id);
    };
  });

  function startActivity(label: string) {
    const entry = $state<{ id: string; current: StatusEntry }>({
      id: crypto.randomUUID(),
      current: { state: 'working', label },
    });
    if (mounted) register(entry);
    return { finish: () => remove(entry.id), progress: (detail: string) => { entry.current.detail = detail; } };
  }
  return { startActivity };
}
