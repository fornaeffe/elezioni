# Parlamento: risultati di una singola simulazione

## Modifica

Implementata la proposta approvata per riforma 2026 e Rosatellum. Il filtro
«Simulazione (vuoto = tutte)» precede «Svuota selezione» e governa Parlamento,
riepilogo centrale, composizione e ricerca delle maggioranze. Conserva le unità
selezionate cambiando ID, ramo o raggruppamento; non modifica gli altri grafici
o il filtro manuale delle tabelle. Errori per ID non interi o fuori intervallo
sono locali al campo e sospendono la visualizzazione.

La vista singola mostra conteggi e maggioranza sì/no, senza medie, mediane o
probabilità. Minimi confermati ed esiti non determinabili rimangono distinti
dagli zeri esatti. Il centro abbrevia l’esito sconosciuto in «n.d.» per evitare
sovrapposizioni ai pallini su mobile, con spiegazione nel tooltip e nei dettagli.
Le soglie domestiche e la proprietà degli uninominali restano invariate.

Il worker legge il campione dalla chiave IndexedDB originale senza scorrere tutte
le simulazioni. `MajorityCatalogue.requested` rimane il denominatore dell’archivio;
`simulation` identifica il filtro e le osservazioni singole non sovrascrivono le
medie. Gli aggregati riportano l’ID originale e un solo campione valutato.
Gruppi e riepilogo usano valori di presentazione neutrali (`value`), condividendo
la somma dei conteggi. La ricerca conserva il motore progressivo e i vincoli:
un campione con livello interno 1 individua nuclei di maggioranza minimi.
Cambio filtro e distruzione invalidano callback e ricerca della vista precedente.

Rimossi i grafici «Eletti medi e percentuali sui voti validi» e «Seggi della singola
simulazione», i relativi componenti/helper inutilizzati e il collegamento
«Risultato di…» dai messaggi con navigazione di ritorno. Restano messaggi, ID,
esportazione e filtro manuale delle tabelle. L’avviso sulle affiliazioni non
ricostruibili degli archivi precedenti è stato trasferito nel Parlamento.
Il dettaglio per categoria/stato resta nelle tabelle; una nuova ispezione
approfondita è registrata come lavoro futuro nel TODO.

Contratti correnti: [compositore](../../tasks/politics-majority-composer.md#singola-simulazione-nel-parlamento)
e [ricerca](../../tasks/politics-majority-search.md).

## Verifica

Da `web/`, eseguiti:

- `npm run check`: zero errori e warning; analisi ufficiale Svelte dei tredici
  componenti modificati senza rilievi, ripetuta sui componenti poi corretti.
- `npx vitest run src/lib/politics/majority.test.ts src/lib/politics/majority-search.test.ts src/lib/politics/stored-majorities.test.ts src/lib/politics/parliament.test.ts src/lib/politics/reform-2026/result-presentation.test.ts src/lib/core/result-service-client.test.ts`:
  47 test passati in sei file.
- Selezione mirata di sette test in `playwright.majority.config.ts`: entrambe le
  leggi, ID originale, assenze/incompletezza, filtri invalidi, focus e digitazione
  di ID con più cifre, ritorno aggregato, selezione condivisa, rinnovo singolo,
  cancellazione e callback tardivi, teardown di sessione e RPC/IndexedDB con
  1.000 simulazioni sintetiche per legge. Passati; ripetuti i quattro casi UI
  poi ampliati e il caso RPC dopo il riordino delle opzioni dell’adattatore.
- Cinque test mirati dell’app compilata da `reform-statistics.spec.ts` e
  `reform-messages.spec.ts`: sezioni e caricamenti indipendenti, selettori,
  refinements, consultazione messaggi/CSV senza navigazione ai risultati e
  famiglie di grafici con archivi precedenti. Passati. L’ultimo caso ha rilevato
  l’avviso legacy perduto con il componente rimosso; ripetuto con esito positivo
  dopo il suo trasferimento. La prova delle sezioni include anche il filtro
  singolo collegato al worker reale dell’app, ripetuta dopo l’ultima modifica.
- Build statica completata durante le prove applicative; restano gli avvisi di
  Vite sulle dimensioni dei chunk e sui tempi dei plugin.
- `git diff --check`: passato.

Evidenze locali sotto `data/derived/`: `acceptance-parliament-single`,
`acceptance-parliament-single-final`, `acceptance-parliament-rpc-final`,
`acceptance-parliament-sections`, `acceptance-parliament-legacy-final` e
`acceptance-parliament-integration-final`. Contengono screenshot e, per il test
RPC, il resoconto `majority-storage.json`. Le prove browser sono 12 casi distinti;
le ripetizioni mirate non sono conteggiate come casi aggiuntivi.

Non eseguite campagne lunghe, fitting o nuove simulazioni di produzione. La
campagna completa resta a lancio di Luca: da `web/`, `npm run acceptance:dev`.
Nessuna migrazione di archivi, database o scenari, né pubblicazione o commit.
