# Compositore di maggioranze nei risultati politici

Implementato il [criterio concordato](../../tasks/politics-majority-composer.md)
nella sezione dopo «Parlamento», inizialmente chiusa. La UI consente selezione
manuale, scorciatoie di coalizione, svuotamento e applicazione dei suggerimenti.
Le scelte sopravvivono alla chiusura e il confine keyed del workspace le resetta
al cambio sessione. Nessuna modifica a scrutinio, generazione o archivi canonici.

`majority.ts` contiene aggregazione per ID di simulazione, probabilità congiunta,
mediane type-7 e ricerca dei primi venti insiemi ammissibili. Il criterio ordina
per cardinalità delle unità e poi per somma delle medie; conserva la regola
speciale delle coppie, le coalizioni intere negli accordi esterni e il gruppo
senza affiliazione indipendente. Nessun filtro sulle probabilità delle finaliste.
Le potature usano limiti superiori sicuri e sono confrontate con un oracolo
esaustivo indipendente su piccoli esempi.

`stored-majorities.ts` normalizza le serie dei due scrutini e usa il contratto
domestico riconosciuto v1.0.0 per le soglie 197/392 e 99/196. Nel Rosatellum la
lista autonoma comprende i propri uninominali; quelli di coalizione restano
un'unità interna separata, calcolabile per differenza solo su operandi esatti.
Non si sottraggono minimi indipendenti. Filings effettivi certificano le assenze;
righe mancanti restano sconosciute. Le statistiche usano tutte le simulazioni
richieste come denominatore; le mediane soltanto i totali esatti disponibili.

Le nuove azioni del servizio risultati riusano autenticazione, cache statistica,
errori diagnostici e blocchi di eliminazione delle sessioni esistenti. La ricerca
si annulla con un token dedicato per risultato/proprietario, distinto
dall'annullamento dell'esecuzione. Il worker seleziona le finaliste sui soli
riepiloghi; legge poi i campioni a pagine, accumulando una unità alla volta in
array tipizzati e condividendola fra lotti di quattro finaliste: memoria O(N)
rispetto al numero di simulazioni, senza matrice di tutte le liste. La UI non
usa mutazioni di stato in effetti e i blocchi await proteggono dalle risposte
superate. Errori localizzati con dettagli diagnostici espandibili.

## Verifica

Da `web/`:

- `npm run check`: zero errori e avvisi.
- Vitest mirato: `majority.test.ts`, `stored-majorities.test.ts`,
  `parliament.test.ts`, `reform-2026/result-series.test.ts`: 19 test passati.
- `npx playwright test --config playwright.majority.config.ts`: due test passati.
  La fixture UI verifica apertura senza richieste premature, tastiera, risposte
  superate, scorciatoie, riapertura, suggerimenti, applicazione e assenza di
  overflow a 360 px. La fixture di storage verifica il servizio reale e IndexedDB
  su 1.000 simulazioni sintetiche per legge, con esiti mancanti/incompleti,
  mediane, proprietario errato, ID invalidi e annullamento.
- Svelte MCP autofixer: nessun problema nei due nuovi componenti principali.
  `git diff --check` verificato.

Le prove browser salvano `web/test-results/majority-composer-*/majority-mobile.png`
e `majority-storage.json` (statistiche, risposte e tempi del percorso reale),
rigenerabili con il comando sopra. Aggiornate la guida politica e le definizioni
dei risultati; completata la voce TODO.

## Limiti

Nessuna campagna lunga, nuovo fitting o accettazione di produzione eseguita.
La fixture UI controlla il componente reale con un RPC sintetico; la seconda
verifica separatamente il servizio reale. Il reset di sessione riusa il confine
keyed già esistente, senza una nuova campagna di navigazione completa.
Il numero di finaliste è limitato a venti, mentre il costo della ricerca può
ancora crescere esponenzialmente con cataloghi avversi: la UI permette di
annullare e non presenta risultati parziali come completi. Le prove sintetiche
non stabiliscono un budget prestazionale per tutti gli scenari di produzione.
