import type { DiagnosticDetails } from '../core/diagnostic-details';
import type { DiagnosticFilter } from '../core/diagnostic-messages';
import type { ScrutinyWarning } from '../core/diagnostics';

type Copy = {
  title: string;
  description: string;
  formatDetails?: (event: ScrutinyWarning) => string | undefined;
};

const regions = [
  '', 'Piemonte', 'Valle d’Aosta', 'Lombardia', 'Trentino-Alto Adige', 'Veneto',
  'Friuli-Venezia Giulia', 'Liguria', 'Emilia-Romagna', 'Toscana', 'Umbria', 'Marche',
  'Lazio', 'Abruzzo', 'Molise', 'Campania', 'Puglia', 'Basilicata', 'Calabria', 'Sicilia', 'Sardegna',
];
// Senate territory IDs embed the ISTAT region code.
const region = (id: string) => {
  const code = /^senato:territory:(\d{2})$/.exec(id)?.[1];
  return code && regions[Number(code)] || id;
};
export const diagnosticChamber = (chamber: NonNullable<ScrutinyWarning['chamber']>) => chamber === 'camera' ? 'Camera' : 'Senato';
const recoveryOutcome = {
  filled: 'Il candidato ha conservato il seggio.',
  unfilled: 'Il recupero non ha coperto il seggio.',
  unresolved: 'L’esito del recupero resta indeterminato.',
};
const formatTransfer = (event: ScrutinyWarning) => {
  const d = event.details;
  if (d?.kind !== 'I13_INTEGER_SEAT_REMOVAL' && d?.kind !== 'I16_REUSED_RECIPIENT_REMAINDER') return;
  const pass = d.pass === undefined ? '' : ` Al passaggio ${d.pass} è stato riutilizzato il resto.`;
  return `Nel territorio ${d.area}, i seggi assegnati a ${d.target} sono passati da ${d.before} a ${d.after}.${pass}`;
};

const entries = {
  I03_DRAW: {
    title: 'Parità risolta mediante sorteggio',
    description: 'Esauriti i criteri espressi dalla legge, la parità è stata risolta con il sorteggio previsto dall’interpretazione provvisoria I03.',
    formatDetails: w => w.details?.kind === 'I03_DRAW'
      ? `Nella fase ${w.details.stage} il sorteggio ha selezionato ${w.details.chosen}.` : undefined,
  },
  I07_CROSS_REGION_RECOVERY: {
    title: 'Recupero in un’altra regione',
    description: 'È stata applicata l’interpretazione provvisoria I07 per cercare un candidato in un’altra regione, conservando l’attribuzione originaria del seggio.',
    formatDetails: w => {
      const d = w.details;
      if (d?.kind !== 'I07_CROSS_REGION_RECOVERY') return;
      const subject = d.route === 'same-list-other-territory' ? 'un candidato della stessa lista' : 'un candidato';
      return `Per un seggio attribuito a ${region(d.origin)} è stato individuato ${subject} in ${region(d.destination)}. ${recoveryOutcome[d.outcome]}`;
    },
  },
  I08_PROVISIONAL_SEATS: {
    title: 'Dotazioni territoriali provvisorie',
    description: 'I seggi territoriali sono ripartiti secondo una stima basata sul censimento, in attesa di una dotazione ufficiale.',
  },
  I10_COALITION_RECOVERY_PRIORITY: {
    title: 'Priorità di recupero nella coalizione',
    description: 'L’interpretazione provvisoria I10 ordina i collegi per il recupero usando il maggior resto disponibile delle liste della coalizione, poi i resti già utilizzati.',
  },
  I12_TERRITORIAL_ELIGIBILITY: {
    title: 'Ammissibilità territoriale delle liste',
    description: 'Almeno una lista non è presentata in tutti i territori. L’interpretazione provvisoria I12 limita l’assegnazione ordinaria ai territori in cui la lista ha presentato candidati, indipendentemente dai voti ottenuti.',
  },
  I13_INTEGER_SEAT_REMOVAL: {
    title: 'Sottrazione di seggi interi',
    description: 'Esauriti i seggi assegnati con i resti che potevano essere sottratti, la correzione ha rimosso un seggio assegnato con la parte intera.',
    formatDetails: formatTransfer,
  },
  I14_REPEATED_REMAINDER_PASS: {
    title: 'Passaggi ripetuti sui resti',
    description: 'Per distribuire i seggi rimasti è stato ripetuto l’ordine dei resti tra le liste o i gruppi che potevano ancora riceverne.',
    formatDetails: w => w.details?.kind === 'I14_REPEATED_REMAINDER_PASS'
      ? `Nel territorio ${w.details.area}, al passaggio ${w.details.pass} restavano ${w.details.remaining} seggi. Destinatari del passaggio: ${w.details.targets.join(', ')}.` : undefined,
  },
  I15_DISJOINED_GROUP_CORRECTION: {
    title: 'Correzione dei gruppi disgiunti',
    description: 'Le eccedenze e le carenze dei gruppi sono corrette separatamente. Le dotazioni iniziali e i diritti dei gruppi restano validi, mentre il totale finale dei seggi del collegio può variare.',
    formatDetails: w => w.details?.kind === 'I15_DISJOINED_GROUP_CORRECTION'
      ? `La dotazione iniziale del collegio era di ${w.details.capacity} seggi. L’attribuzione comunicata alla circoscrizione era di ${w.details.entitlement} seggi.` : undefined,
  },
  I16_REUSED_RECIPIENT_REMAINDER: {
    title: 'Riutilizzo dei resti dei destinatari',
    description: 'Esauriti i resti dei destinatari ancora inutilizzati, è stato ripreso l’ordine dei resti già utilizzati.',
    formatDetails: formatTransfer,
  },
  I17_ZERO_VOTE_CORRECTION_RECIPIENT: {
    title: 'Esclusione di destinatari senza voti',
    description: 'Nelle correzioni N16 con tetto alla Camera, una lista può ricevere un seggio solo nelle circoscrizioni in cui ha ottenuto voti.',
    formatDetails: w => w.details?.kind === 'I17_ZERO_VOTE_CORRECTION_RECIPIENT'
      ? `Esclusioni per assenza di voti: ${w.details.recipients.join(', ')}.` : undefined,
  },
  R26_SEAT_SOURCE: {
    title: 'Fonte delle dotazioni territoriali',
    description: 'La fonte indica come sono stati determinati i seggi spettanti ai territori.',
    formatDetails: w => w.details?.kind === 'R26_SEAT_SOURCE'
      ? w.details.method === 'census' ? `Per il rinnovo simulato sono state usate dotazioni provvisorie I08, stimate sulla base del censimento${w.details.censusDate ? ` del ${w.details.censusDate}` : ''}.`
        : 'Dotazioni tratte dal decreto di assegnazione indicato nella fonte.' : w.message,
  },
  R26_POPULATION_NOTICE: {
    title: 'Ricostruzione della popolazione territoriale',
    description: 'Le fonti geografiche della simulazione riportano una stima, una corrispondenza censuaria o una riconciliazione territoriale.',
    formatDetails: w => w.message,
  },
  R26_CONDITIONAL_CANDIDATES: {
    title: 'Candidati e recuperi condizionati al modello',
    description: 'Identità degli eletti, copertura dei seggi e recuperi con preferenze sintetiche dipendono dal modello e dal profilo scelto. I profili descrivono scenari di sensibilità.',
  },
  R26_PAIRED_MEAN_MODE: {
    title: 'Ipotesi del modello congiunto Camera e Senato',
    description: 'La quota comune ancora le log-odds. I riferimenti espliciti per ramo hanno precedenza. La modalità media conserva incertezza e covarianza tra i rami. Per valutare la sensibilità del premio congiunto, confronta profili diversi usando gli stessi seed.',
  },
  R26_FAST_SHARE_REFERENCE: {
    title: 'Riferimenti per le quote di lista',
    description: 'Le quote modificano il riferimento delle liste mantenendo la probabilità di voto valido. Affluenza e voto non valido hanno input separati. I componenti senza stima diretta usano i riferimenti e le ipotesi dichiarati. La dipendenza tra rami è un’ipotesi di sensibilità.',
  },
  R26_RUN_ERROR: { title: 'Simulazione non completata', description: 'Un errore ha impedito di completare la simulazione.' },
  ROSATELLUM_EXECUTION_ERROR: {
    title: 'Simulazione non completata',
    description: 'La generazione dei voti o lo scrutinio Rosatellum si è interrotto per un errore.',
    formatDetails: w => w.reason === 'generation-failed' ? 'Errore nella generazione dei voti.'
      : w.reason === 'scrutiny-failed' ? 'Errore durante lo scrutinio.' : undefined,
  },
  COMMON_CONTRAST_FALLBACK: { title: 'Contrasto Camera-Senato stimato', description: 'È stato usato un contrasto stimato per un gruppo privo di un riferimento diretto tra Camera e Senato.' },
  NORMALIZED_SHARES: { title: 'Quote dei voti normalizzate', description: 'Le quote di voto valido fornite sono state riportate a un totale del 100%.' },
  NORMALIZED_REFERENCE_CENTRES: { title: 'Quote di riferimento normalizzate', description: 'I valori centrali di riferimento sono stati riportati a un totale del 100%.' },
  LEGACY_UNMAPPED_POLITICAL_PROXY: { title: 'Composizione storica stimata', description: 'La composizione dei voti storici è stata stimata sulle liste depositate, mantenendo l’affluenza storica.' },
  LEGACY_CHOICE_SET_POLICY: { title: 'Quote condizionate alle liste depositate', description: 'Le quote sono calcolate sulle liste depositate. Le destinazioni incomplete non aumentano automaticamente il non-voto.' },
  POLL_REFERENCE_ASSUMPTIONS: { title: 'Quote informate dai sondaggi', description: 'Il modello usa quote di riferimento informate dai sondaggi, con incertezza e stime sostitutive non calibrate.' },
  POLL_UNMAPPED_HISTORY_PROXY: { title: 'Stima in assenza di corrispondenze storiche', description: 'Sono stati usati l’affluenza storica e un sostegno stimato per le liste senza corrispondenze disponibili.' },
  POLL_TERRITORIAL_PROXY: { title: 'Profilo territoriale stimato', description: 'La distribuzione territoriale del voto di una lista è stata stimata.' },
  BONUS_SELECTION_CONSTRAINTS: { title: 'Composizione del premio adattata', description: 'Le candidature per il premio sono state adattate ai candidati disponibili o ai vincoli di lista e di genere.' },
  RESULT_CANCELLED: { title: 'Calcolo annullato', description: 'L’esecuzione è stata annullata. Sono disponibili le simulazioni già salvate.' },
  RESULT_INTERRUPTED: { title: 'Calcolo interrotto', description: 'L’esecuzione si è interrotta. Sono disponibili le simulazioni già salvate.' },
  RESULT_EXECUTION_ERROR: { title: 'Errore di esecuzione', description: 'Un errore ha interrotto il calcolo.' },
  RESULT_STORAGE_ERROR: { title: 'Errore di salvataggio', description: 'Il salvataggio dei risultati si è interrotto per un errore.' },
  WORKER_ERROR: { title: 'Errore di esecuzione', description: 'Il processo di calcolo si è interrotto per un errore.' },
} satisfies Record<DiagnosticDetails['kind'], Copy & Required<Pick<Copy, 'formatDetails'>>> & Record<string, Copy>;

const catalog: Readonly<Record<string, Copy>> = entries;

export function diagnosticCopy(code: string): Copy {
  if (Object.hasOwn(catalog, code)) return catalog[code];
  const stage = /^R26_(N\d+)_NON_COMPUTABLE$/.exec(code)?.[1];
  return stage ? {
    title: `Fase ${stage} non calcolabile`,
    description: `Lo scrutinio si è fermato alla fase ${stage}. La simulazione resta nel totale richiesto.`,
  } : { title: code, description: 'Per questo codice è disponibile il messaggio originale.' };
}

export const diagnosticSeverityLabel = (severity: string | undefined) => severity === 'error' ? 'Errore' : severity === 'info' ? 'Informazione' : 'Avviso';

export function diagnosticOccurrence(w: ScrutinyWarning) {
  const copy = diagnosticCopy(w.code);
  return copy.formatDetails?.(w) ?? (copy.title === w.code ? w.message : copy.description);
}

export function diagnosticSeatLabel(id: string) {
  if (!id.startsWith('[')) return id;
  try {
    const tuple: unknown = JSON.parse(id);
    if (!Array.isArray(tuple) || tuple.length !== 5) return id;
    const [chamber, category, college, list, ordinal] = tuple;
    if ((chamber !== 'camera' && chamber !== 'senato') || category !== 'ordinary' ||
        typeof college !== 'string' || typeof list !== 'string' || !Number.isSafeInteger(ordinal)) return id;
    return `Seggio ordinario n. ${ordinal} della lista ${list}, collegio ${college} (${diagnosticChamber(chamber)})`;
  } catch {
    return id;
  }
}

export function diagnosticMatcher(filter: DiagnosticFilter) {
  const text = filter.text?.toLocaleLowerCase('it');
  const reason = filter.reason?.toLocaleLowerCase('it');
  return (w: ScrutinyWarning): boolean => {
    if (filter.code && filter.code !== w.code || filter.severity && filter.severity !== (w.severity ?? 'warning') ||
        filter.chamber && filter.chamber !== w.chamber || filter.simulation !== undefined && filter.simulation !== w.simulationId ||
        reason && !`${w.reason ?? ''}\n${w.message}`.toLocaleLowerCase('it').includes(reason)) return false;
    if (!text) return true;
    const copy = diagnosticCopy(w.code);
    return [w.code, copy.title, copy.description, w.message, w.reason, copy.formatDetails?.(w),
      w.seatId && diagnosticSeatLabel(w.seatId)]
      .some(part => part?.toLocaleLowerCase('it').includes(text));
  };
}
