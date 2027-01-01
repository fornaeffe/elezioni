import type { StatusError } from '../../app-status.svelte';
import type { VoteEffectPageFailure } from './page-controller';

/** Localize once at the UI boundary; keep the original diagnostic expandable. */
export function voteEffectPageError(f: VoteEffectPageFailure): StatusError {
  const label = { restore: 'Analisi salvate non caricate', source: 'Scenario non caricato', estimate: 'Stima centrale di h non disponibile', run: 'Analisi non completata',
    resume: 'Ripresa non riuscita', load: 'Analisi richiesta non disponibile in questo browser', delete: 'Analisi non eliminata',
    storage: 'Modalità di salvataggio non cambiata', evidence: 'Dettagli delle simulazioni non caricati', save: 'Impostazioni della pagina non salvate',
    export: 'Analisi CSV non scaricata' }[f.operation];
  const code = f.diagnostic.code;
  const detail = code === 'VOTE_EFFECT_NO_DRAFT' ? 'Apri l’editor per creare uno scenario oppure importa un file di scenario politico.'
    : code === 'VOTE_EFFECT_STORAGE_QUOTA' ? 'Libera spazio nel browser e riprendi la copia salvata, oppure scegli esplicitamente la memoria temporanea.'
    : code === 'VOTE_EFFECT_NOT_FOUND' ? 'Il collegamento identifica dati locali a questo browser. Seleziona un’altra analisi o avviane una da scenario.'
    : /IMPLEMENTATION_MISMATCH|PROVENANCE_MISMATCH|INVALID_CHECKPOINT/.test(code) ? 'Questa copia non può essere ripresa con i dati o la versione correnti. Conserva i dettagli e avvia una nuova analisi dallo scenario.'
    : f.operation === 'source' ? 'Importa uno scenario politico valido e verifica che i suoi dati esatti siano disponibili. Puoi correggerlo nell’editor.'
    : f.operation === 'save' ? 'Le impostazioni rimangono disponibili in questa pagina. Verifica lo spazio e le autorizzazioni di archiviazione del browser.'
    : f.operation === 'export' ? 'I risultati rimangono disponibili. Verifica che il browser consenta il download e riprova.'
    : 'Consulta i dettagli. I dati già salvati restano disponibili per un nuovo tentativo.';
  return { state: 'error', label, detail, diagnostics: [f.diagnostic] };
}
