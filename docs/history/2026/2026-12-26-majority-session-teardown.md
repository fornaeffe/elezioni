# Compositore di maggioranze: annullamento al cambio sessione

Luca ha segnalato risultati assenti dopo un'esecuzione di 1.000 simulazioni con
otto worker e data 9 maggio 2027, nonostante lo stato verde. La console indicava
`Cannot read properties of null (reading 'id')`, da `PoliticsSessionResults`
attraverso `PoliticsResultStatistics` fino a `PoliticsMajorityComposer.cancel`.

## Causa e correzione

Il controller azzera `viewed` prima di eseguire o caricare una sessione. Durante
lo smontaggio, `onDestroy(cancel)` rileggeva ID, proprietario e client dalle prop
reattive, quando la sessione poteva essere già nulla o sostituita. Nel primo caso
l'eccezione interrompeva l'aggiornamento dei risultati; nel secondo la richiesta
di annullamento usava l'identità della nuova sessione. Lo stato dell'esecuzione
restava indipendente da questo errore di rendering.

La riproduzione richiede una precedente ricerca di combinazioni suggerite,
anche conclusa, perché il suo riferimento rimane disponibile per l'annullamento.
I soli cambiamenti a data, simulazioni e worker non hanno riprodotto il difetto.

`PoliticsMajorityComposer` acquisisce ora client, ID del risultato, proprietario
e token all'avvio della ricerca. Conserva una callback di annullamento che usa
esclusivamente questi valori, rimuovendola prima di invocarla. Il riferimento
non richiede stato reattivo. Restano invariati i confini keyed delle sessioni,
la gestione delle risposte superate e i contratti del servizio risultati.

## Verifica

`MajoritySessionHarness.svelte` monta i componenti reali dei risultati con
record e RPC sintetici. Riproduce il controller non reattivo e la vista derivata
del workspace: rendere direttamente reattivo il record nasconderebbe il difetto
durante lo smontaggio. Il nuovo test copre azzeramento e sostituzione diretta
con ricerca mai avviata, conclusa o pendente. Controlla la comparsa dei nuovi
risultati, l'assenza di eccezioni, l'identità completa dell'annullamento e la
risposta tardiva della ricerca precedente.

Da `web/`:

- Prima della correzione, `npx playwright test --config playwright.majority.config.ts
  --grep "session teardown" --max-failures=1` falliva nel caso di azzeramento con
  ricerca conclusa: i nuovi risultati non comparivano.
- Dopo la correzione, `npx playwright test --config playwright.majority.config.ts`:
  tre test passati, compresi i sei casi del nuovo test e le precedenti verifiche
  UI e storage/RPC, in 7,8 secondi.
- `npm run check`: zero errori e avvisi.
- Svelte MCP autofixer: nessun problema nel componente modificato e nella nuova
  fixture Svelte. `git diff --check` verificato.

Log completi in `data/derived/majority-session-lifecycle/`: `red.log`, `green.log`
e `check.log`. La prova storage usa 1.000 simulazioni sintetiche per legge;
non esegue fitting o generazione di voti.

Nessuna campagna lunga né riesecuzione dello scenario segnalato. Non è stato
ispezionato l'archivio browser di Luca: la conservazione dei suoi risultati non
è stata verificata. Nessuna modifica a generazione, scrutinio o dati salvati.
