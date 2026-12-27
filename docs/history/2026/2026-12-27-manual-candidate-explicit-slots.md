# Candidati manuali solo nelle candidature esplicite

## Modifica e decisioni

La sezione individuale aveva reso visibile il riutilizzo automatico di persone
fissate nella riforma: entravano nei gruppi di riuso ordinario e il pianificatore
del premio poteva aggiungere una candidatura ordinaria qualificante.

Le nuove esecuzioni Common Politics applicano la regola approvata: una persona
manuale compare esclusivamente nei propri fissaggi attivi. Il generatore esclude
gli ID dei template dai gruppi di riuso; le persone sintetiche, comprese quelle
dei listini del premio, rimangono riutilizzabili entro i limiti esistenti.
Le pluricandidature manuali esplicite restano ammesse. Rosatellum già separava
fissaggi e candidature generate; i nuovi test coprono anche questo confine.

Il pianificatore condiviso tra preparazione e generazione considera soltanto
prefissi che contengono già ogni persona manuale richiesta dal premio in una
posizione ordinaria esplicita qualificante. Le persone manuali senza una
corrispondente dichiarazione nel listino bloccano quel prefisso. Rimossi la
ricerca delle assegnazioni ordinarie aggiuntive e il relativo campo `assignments`;
gli slot vuoti dei prefissi selezionati ricevono esclusivamente persone generate.

Una composizione incompatibile interrompe la preparazione con
`POLITICS_BONUS_CANDIDATURES_INCOMPATIBLE`. La diagnostica conserva ramo,
territorio/soggetto e persone coinvolte. Il confine UI fornisce il messaggio
italiano sui fissaggi ordinari, il prefisso e i vincoli di genere, senza
correggere automaticamente lo scenario. Il normale contratto degli errori
conserva codice, messaggio e stack attraverso il worker.

Come richiesto, nessuna verifica finale aggiuntiva in runtime confronta tutte le
candidature con i fissaggi: la proprietà deriva dalla costruzione ed è verificata
nei test. Restano i controlli legali e di consistenza preesistenti. Non sono stati
aggiunti flag di compatibilità, versioni di schema o un ramo per riprodurre le
precedenti esecuzioni di produzione. La riproduzione esatta richiede la revisione
originale dell'app. Gli archivi già salvati e il loro dettaglio individuale non
vengono riscritti o filtrati.

Contratti correnti: [generazione dei candidati](../../politics-reform-2026-candidates.md),
[scenario comune](../../common-politics-scenario/contract.md) e
[risultati](../../web-workspaces.md#politics-result-components).

## Verifica

- `npm run check`: zero errori e avvisi. Analisi ufficiale Svelte del componente
  modificato senza rilievi.
- 56 test passati nei file `bonus-candidates.test.ts`, `generation.test.ts`,
  `scenario-editor.test.ts`, `candidate-results.test.ts` ed
  `execution/error-diagnostic.test.ts`.
- Altri 8 test mirati passati in `execution.test.ts`, per entrambe le leggi e
  M01/M02, compresa l'incompatibilità rilevata prima della generazione e il
  trasporto della diagnostica. I restanti 19 test del file erano esclusi dal
  filtro, non saltati per dati mancanti.
- Le proprietà sono controllate confrontando nei test tutti gli slot manuali
  effettivi con quelli dichiarati, per più ID di simulazione, probabilità di
  riuso 0 e 1, ID manuali con prefisso sintetico, fissaggi ordinari multipli,
  listini e collegi speciali. Il riuso sintetico fino a cinque candidature e
  la ripetibilità nella versione corrente restano verificati.
- Adeguati i casi positivi che dipendevano dall'inserimento ordinario implicito:
  ora dichiarano anche il necessario fissaggio ordinario. Aggiunti casi negativi
  per assenza del fissaggio, posizione non qualificante e predecessore manuale
  privo di dichiarazione nel premio. Nessuna fixture congelata modificata.
- Test Chromium mirato `fixed bonus incompatibility` passato: messaggio,
  spiegazione correttiva, diagnostica e scenario persistito invariato. Il test
  usa un errore controllato al confine di preparazione; i test M01/M02 esercitano
  invece l'errore prodotto dalla preparazione reale su fixture ridotte.
- Build statica completata durante il test browser; restano gli avvisi Vite su
  dimensione dei chunk e tempi dei plugin.

Log completi: `data/derived/fixed-candidate-generation/2026-12-27/`.
Nessuna campagna lunga eseguita; l'accettazione completa resta a Luca:
`npm run acceptance:dev`, da `web/`.
