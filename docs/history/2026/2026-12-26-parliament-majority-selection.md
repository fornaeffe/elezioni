# Compositore integrato nel Parlamento e selezione dal grafico

Attuata la modifica approvata: il compositore è una sottosezione visibile del
Parlamento, sotto grafico e legenda. Il clic su un pallino seleziona/deseleziona
la sua lista o, nella vista per coalizioni, tutte le unità della coalizione.
Una coalizione parziale viene prima completata, poi deselezionata. Anelli
continui/tratteggiati e testo in legenda distinguono selezione completa/parziale;
hover e focus hanno evidenziazioni distinte.

I pulsanti nativi della legenda offrono la stessa azione da tastiera o tocco,
anche per gruppi senza pallini. I singoli seggi non aggiungono fermate di
tabulazione. Le scelte sopravvivono al cambio di ramo/raggruppamento e alla
chiusura del Parlamento; il confine keyed della sessione le resetta. Applicare
un suggerimento o svuotare la selezione aggiorna immediatamente lo stesso stato.
I risultati della selezione sono annunciati senza spostare il focus.

## Modello e responsabilità

`PoliticsParliament` possiede catalogo, filtri e selezione. `parliament.ts`
trasforma il catalogo esistente in gruppi con ID stabili e unità disgiunte;
`ParliamentChart` possiede interazione e stili generici. `PoliticsMajorityComposer`
gestisce richieste, indicatori, suggerimenti e annullamento della ricerca,
conservando l’identità acquisita all’avvio del lavoro. Nessuna mutazione di
stato in `$effect`; i blocchi await continuano a proteggere dalle risposte superate.
Rimosso il passaggio delle liste dello scenario attraverso i componenti risultati:
il catalogo autenticato fornisce già identità e appartenenze.

Il Parlamento usa ora le medie delle stesse unità del compositore. Nel Rosatellum
le liste autonome comprendono i propri uninominali; quelli di coalizione restano
separati nella vista per liste. Nella riforma le coalizioni sommano le affiliazioni
finali delle liste aderenti, anziché mostrare le serie `subject` di titolarità
elettorale. L’unità senza affiliazione resta indipendente in entrambe le viste.
Medie sconosciute restano `n.d.` in legenda, distinte dagli zeri; somme parziali
sono minimi. Non si sottraggono minimi indipendenti per disegnare uninominali.

All’avvio si legge soltanto il catalogo, senza campioni per simulazione.
L’aggregazione richiede selezione non vuota e Parlamento aperto; i suggerimenti
richiedono un’azione esplicita. Contratti di calcolo, scrutinio, generazione,
archivi e dati di produzione restano invariati. Aggiornati guida politica,
[contratto UI](../../tasks/politics-majority-composer.md#interfaccia-e-reattività)
e [mappa dei componenti](../../web-workspaces.md#politics-result-components).

## Verifica

Da `web/`:

- `npm run check`: zero errori e avvisi.
- `npx vitest run src/lib/politics/parliament.test.ts src/lib/politics/majority.test.ts src/lib/politics/stored-majorities.test.ts`:
  16 test passati. Copertura dei due raggruppamenti, affiliazioni/titolarità,
  Rosatellum, dati mancanti/zero, ID, selezioni parziali e geometria.
- `npx playwright test --config playwright.majority.config.ts`: 5 test passati,
  inclusi tastiera, pallini, anelli, persistenza delle scelte, risposte superate,
  errori locali, rinnovo singolo, suggerimenti e reset di sessione. La fixture
  storage esercita il servizio reale su 1.000 simulazioni sintetiche per legge.
- `npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts --grep "result sections distinguish" --workers=1`:
  1 test passato nella pagina dell’app costruita per produzione, incluso il clic
  sul pallino con aggregazione reale. La vecchia fixture usava proprietari
  `constructed-*` estranei allo scenario eseguito del viewer: allineati gli ID
  delle sue serie nazionali per questa prova, senza fallback nel codice runtime.
- Svelte MCP autofixer: nessun problema nei tre componenti principali, nella
  guida aggiornata e nella fixture di cambio sessione. `git diff --check` passato.

Log completi in `data/derived/parliament-majority-selection/`: `check.log`,
`unit.log`, `browser.log`, `integration.log`. Report selettivi in
`web/test-results/parliament-majority/report.json` e
`web/test-results/parliament-integration/report.json`; nelle rispettive directory
`artifacts/` sono conservate immagini desktop/mobile e prove storage.
Esaminate le immagini della fixture interattiva; assenza di overflow verificata
a 360 px. La build passa con l’avviso Vite sui chunk oltre 500 kB.

Nessuna campagna lunga o nuovo fitting. Le prove usano dati sintetici e non
stabiliscono l’accettazione di produzione né una verifica con lettore di schermo
o dispositivo touch fisico.
