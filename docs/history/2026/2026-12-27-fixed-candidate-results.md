# Risultati per candidato fissato

## Modifica

Implementata la proposta approvata per riforma 2026 e Rosatellum. La sezione
richiudibile «Risultati per candidato» segue «Eletti per collegio o circoscrizione»
(quando presente). Compare per i soli candidati con fissaggi attivi nello
scenario eseguito, anche se mai eletti. Riutilizza la combobox condivisa,
seleziona inizialmente il primo nome alfabetico e conserva la selezione durante
chiusura/riapertura. Con un solo candidato mostra direttamente il dettaglio.

La scheda comprende probabilità complessiva e per candidatura, camera,
territorio, lista/coalizione e posizione. La probabilità complessiva conta una
volta ogni simulazione; gli slot descrivono l'elezione finale dopo opzioni e
recuperi. Un seggio del premio recuperato tramite una candidatura ordinaria
appartiene allo slot ordinario di destinazione. Gli slot aggiuntivi generati per
persone fissate sono inclusi e identificati. Gli esiti sconosciuti e le
simulazioni non salvate conservano il denominatore richiesto: intervalli
minimo–massimo, oppure `n.d.` se manca qualunque esito determinato.

`candidate-results.ts` possiede il contratto versionato e l'accumulatore;
`candidate-result-adapters.ts` traduce gli esiti delle due leggi senza cambiare
lo scrutinio. Il coordinatore salva il catalogo prima di avviare i worker,
anche per un'interruzione senza simulazioni salvate. Il catalogo occupa lo stesso
ordinale iniziale in tutti i batch; gli esiti individuali vengono salvati per
simulazione. I formati generici di archivio/esportazione conservano le nuove
tabelle senza duplicare la logica di esportazione.

Il servizio risultati legge le tabelle progressivamente alla prima apertura e
mantiene una cache ricostruibile di massimo quattro sessioni, invalidata dal
manifesto e dalla cancellazione. La UI gestisce ricerca, caricamento e retry;
gli errori operativi mantengono codice e diagnostica nei dettagli espandibili.
Nessuna mutazione di stato dentro `$effect()`.

## Compatibilità e limiti

Gli archivi precedenti della riforma consentono di ricostruire gli eletti e gli
slot fissati tramite i luoghi finali. Le colonne di destinazione mancanti
producono dettagli sconosciuti, non zeri; le candidature aggiuntive generate non
erano conservate. Gli archivi Rosatellum precedenti non conservano gli esiti
individuali e possono non avere il raccordo geografico necessario a identificare
i fissaggi uninominali attivi. Non vengono caricati dati geografici più recenti
né rieseguite simulazioni per ricostruire informazioni mancanti.

La modifica riguarda le politiche; non modifica risultati regionali, norme di
scrutinio, fixture congelate o dati di produzione. Contratti e punti d'ingresso
sono nella [mappa dei risultati](../../web-workspaces.md#politics-result-components).

## Verifica

- `npm run check`: zero errori e avvisi. Analisi ufficiale Svelte dei tre
  componenti modificati senza rilievi.
- 13 test mirati passati in `candidate-results.test.ts`,
  `stored-candidate-results.test.ts` e nella selezione `keeps declared candidate`
  di `execution.test.ts` (gli altri 19 casi di quel file sono esclusi dal filtro):
  denominatore, omonimi, zero eletti, fissaggi inattivi, candidati generati,
  slot aggiuntivi, opzioni/recuperi, esiti incompleti, dati malformati e cache.
- Test Chromium `candidate-results.spec.ts` passato con dati sintetici e worker risultati reale:
  ordine, caricamento su apertura, errore e retry, ricerca, probabilità,
  selezione mantenuta e assenza della sezione senza fissaggi. Verifica a 390 px
  limitata alla nuova sezione e allo scorrimento della sua tabella.
- Build statica completata durante il test applicativo. Restano gli avvisi di
  Vite sulle dimensioni dei chunk e sui tempi dei plugin.

Log completi delle verifiche mirate in
`data/derived/candidate-results/2026-12-27/`. Nessuna campagna lunga eseguita;
l'accettazione completa resta da lanciare con `npm run acceptance:dev` da `web/`.
