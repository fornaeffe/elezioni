# Ricerca progressiva dei nuclei minimi di maggioranza

Sostituito il criterio per cardinalità e seggi medi con la
[ricerca approvata dei nuclei minimi per probabilità](../../tasks/politics-majority-search.md).
Le combinazioni comprendono anche parti di coalizioni diverse, senza dedurre
vicinanze politiche. I livelli predefiniti 50%, 80%, 95% sono modificabili.
Una proposta viene pubblicata solo dopo aver verificato il raggiungimento del
livello e il suo mancato raggiungimento togliendo ciascun membro. Per il rinnovo
congiunto conta il successo simultaneo nei due rami; con dati incompleti servono
limiti inferiori per il nucleo e superiori per le riduzioni.

`majority-search.ts` esplora tutti i nuclei certificabili con potature monotone,
anticipando singole unità, soggetti interi e loro unioni. Le medie influenzano
solo l’ordine di scoperta. Le ricette delle unità vengono lette una volta per
ricerca e riutilizzate nel worker. La selezione manuale conserva l’accumulo
O(N); il motore condivide con essa la classificazione degli esiti e le mediane.
Non cambiano le dotazioni, i contratti di affiliazione o gli archivi.

Il protocollo degli aggiornamenti intermedi è separato da quello degli archivi
e vincolato alla richiesta. Invia solo proposte già certificate, con flush
delle proposte in attesa anche prima di un errore operativo. Interruzione ed
errore tardivo conservano quanto trovato. Callback obsoleti vengono ignorati;
la distruzione interrompe sul client e sulla sessione originali soltanto lavori
ancora attivi. La fixture di teardown è stata aggiornata a questo comportamento.

`PoliticsMajorityStats` mantiene gli indicatori manuali; ricerca, famiglie e
schede sono componenti distinti con stato e stili propri. I rinforzi si
raggruppano per inclusione, con una sola scheda per estensioni condivise.
I dettagli mostrano guadagno di probabilità e probabilità/calo senza ciascun
membro. Famiglie e rinforzi si visualizzano a gruppi di dieci, senza limitare
la ricerca; i rinforzi si montano aprendo i dettagli. Aggiornate guida, mappa
dei moduli e specifiche, rimuovendo le regole correnti ormai superate.

## Verifiche

- `npm run check`: zero errori e avvisi; Svelte autofixer senza rilievi nei
  componenti modificati, compresa la guida e la fixture di cambio sessione.
- Vitest mirato: 29 test passati in cinque file (`majority`, `majority-search`,
  `stored-majorities`, `parliament`, `result-service-client`). Oracolo indipendente
  su tutti i sottoinsiemi di piccoli casi; probabilità congiunta, ricomposizioni,
  dati sconosciuti, certificazione, interruzione, errore tardivo, famiglie e
  riuso delle letture. Nessuna cache esponenziale delle valutazioni.
- `npx playwright test --config playwright.majority.config.ts`: 12 test passati
  in circa 14 secondi. UI progressiva, applicazione delle proposte, conservazione
  dopo interruzione/errore, rinforzi, livelli, visualizzazione incrementale,
  cambio sessione e risposte tardive. Verifiche esistenti di Parlamento,
  tastiera, mobile e IndexedDB con 1.000 simulazioni sintetiche per legge passate.
- Il primo lancio browser mirato aveva un selettore ambiguo nel nuovo test:
  corrispondeva sia al gruppo SVG sia al pulsante della legenda. Selettore
  ristretto alla legenda; nessuna modifica al comportamento per risolverlo.
- Caso sintetico con 12 unità, 1.000 simulazioni e totali conservati in entrambi
  i rami: prima proposta in circa 7 ms, completamento in circa 1.29 s,
  1.320 nuclei e 20.148 valutazioni. È una misura del motore TypeScript in Node,
  senza lettura IndexedDB, rendering o tempi di trasporto; non è una promessa
  sui tempi degli archivi reali. Il caso verifica anche l’assenza del limite 20.
- Screenshot mobile esaminato: contenuti leggibili e nessuno scorrimento
  orizzontale nella fixture. `git diff --check` senza errori.

Log completi in
[`data/derived/majority-probabilistic-search/`](../../../data/derived/majority-probabilistic-search/):
`unit-final.log`, `check-final.log`, `browser-final.log`; il log Vitest include
le misure del caso sintetico. Le prove browser conservano screenshot e
`majority-storage.json` in `web/test-results/majority-composer-*/`.

## Limiti

Ricerca e numero di nuclei rimangono esponenziali nel caso peggiore. La matrice
dei seggi richiede memoria O(unità × simulazioni × rami); caricamento e
indicizzazione iniziale precedono il primo nucleo. Con esiti mancanti,
completamento significa esaurimento dei nuclei certificabili, non esclusione
di ogni possibile alternativa. Nessuna campagna lunga, acceptance di produzione,
misura su grandi archivi reali, pubblicazione o commit eseguiti.
