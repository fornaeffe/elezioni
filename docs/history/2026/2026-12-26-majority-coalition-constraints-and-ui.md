# Vincoli delle maggioranze e costi dell’interfaccia

Luca ha segnalato circa 2.000 nuclei e una UI molto lenta sullo scenario di
default. Questa osservazione proviene dall’utente: non è stata riprodotta su
un suo archivio reale. Il codice mostrava due costi aggiuntivi al rendering
delle schede: confronti fra tutte le proposte a ogni raggruppamento e montaggio
non limitato dei collegamenti ai rinforzi condivisi, anche con sole dieci
famiglie visibili. Le proposte erano inoltre risultati immutabili avvolti
in proxy reattivi profondi.

## Modifiche

Il [contratto della ricerca](../../tasks/politics-majority-search.md) ora mantiene
intere le coalizioni negli accordi con altri soggetti, per default. Il checkbox
«Mantieni intere le coalizioni negli accordi con altri soggetti» permette di
tornare alla ricerca libera. I sottoinsiemi interni a una sola coalizione
restano ammessi. L’opzione attraversa client, RPC e worker; l’assenza del campo
equivale al vincolo attivo.

La ricerca genera direttamente domini interni alle coalizioni e un dominio di
coalizioni complete/unità autonome. Non si limita a filtrare le precedenti
finaliste. La minimalità è relativa agli insiemi ammissibili: negli accordi
misti si rimuove un intero blocco, mentre dentro una sola coalizione o nella
ricerca libera si rimuovono singole unità. Ogni sottoinsieme proprio ammissibile
è contenuto in una delle riduzioni massimali verificate. Passando da un accordo
misto a una sola coalizione, la riduzione ricalcola le componenti rimovibili.
Le unità sempre a zero restano nei blocchi completi: l’integrità dipende dallo
scenario, non dai seggi. Il contratto effimero delle proposte esplicita rimozioni
con uno o più ID; nessuna modifica a scrutinio, archivi o database.

Ridotti anche tre costi locali dell’UI:

- raggruppamento per cardinalità, con confronti solo contro radici più piccole
  e maschere BigInt; ordine di scoperta e assegnazione dei rinforzi invariati;
- `SvelteMap` per proposte immutabili, senza reattività profonda; la risposta
  terminale non sostituisce le proposte già ricevute;
- montaggio su apertura di ruoli dei membri e rinforzi condivisi, questi ultimi
  visualizzati a gruppi di dieci. Rimane il caricamento su apertura dei rinforzi
  propri e la visualizzazione incrementale delle famiglie già esistenti.

Aggiornate guida e specifica per rendere esplicito il significato della
minimalità sotto vincolo. Non applicati limiti euristici ai nuclei trovati.

## Verifiche

- `npm run check`: zero errori e avvisi. Svelte autofixer senza rilievi nei tre
  componenti modificati e nella guida.
- Vitest mirato: 31 test passati in cinque file. Oracolo indipendente su tutti
  i sottoinsiemi ammissibili, con vincolo attivo e disattivo; coalizione completa
  con membro a zero, minima solo nei vincoli; equivalenza del raggruppamento
  con l’implementazione ingenua su proposte disordinate e oltre 64 unità.
- Suite Playwright dedicata: 14 test passati in circa 15 secondi, compresi
  checkbox e ricomposizioni, progressione, interruzione, errore tardivo,
  sessioni, mobile/tastiera e dati sintetici IndexedDB per entrambe le leggi.
- Fixture di presentazione con due radici e 2.000 rinforzi condivisi: 75 elementi
  DOM nella sezione a dettagli chiusi, zero collegamenti ai rinforzi montati;
  apertura con dieci collegamenti, poi venti, chiusura con zero; apertura dei
  rinforzi propri con dieci schede aggiuntive e 346 elementi nella sezione.
  Il numero di proposte rimane 2.002. La fixture isola il costo di presentazione,
  senza fitting o ricerca elettorale.
- Caso del motore con 12 unità e 1.000 simulazioni sintetiche: 310 nuclei,
  prima proposta in circa 7 ms, completamento in circa 273 ms, 4.445 valutazioni.
  Sono misure Node senza IndexedDB/rendering, non tempi dello scenario reale.
- Il primo nuovo test DOM assumeva il separatore delle migliaia per 2002; il
  browser italiano lo omette per quattro cifre. Corretta solo l’asserzione
  per accettare entrambe le formattazioni; nessun cambiamento ai dati della UI.
- `git diff --check` passato.

Log completi in
[`data/derived/majority-coalition-constraints/`](../../../data/derived/majority-coalition-constraints/):
`unit-final.log`, `check-final.log`, `browser-final.log`, `diff-check.log` e
`dense-ui.summary.json`. La suite browser conserva anche la summary DOM in
`web/test-results/majority-composer-*/majority-dense-ui.summary.json`.

## Limiti e ulteriori strategie proposte

Nessuna campagna lunga o misura su archivi reali eseguita. La ricerca rimane
esponenziale nel caso peggiore; il raggruppamento può ancora essere quadratico
quando molte radici di dimensioni diverse si sovrappongono. Le relazioni fra
famiglie non sono eliminate e possono essere numerose, anche se non tutte
montate nel DOM.

Come ulteriore intervento, valutare pagine fisse al posto dell’accumulo
«Mostra altre», per mantenere costante il DOM anche dopo molti clic. Per output
liberi ancora grandi, valutare un indice incrementale delle famiglie nel worker,
evitando anche il ricalcolo sul main thread. Sono proposte, non implementazioni
di questa modifica; la virtualizzazione avrebbe senso se si volesse mantenere
uno scorrimento continuo, con maggiore complessità di focus e accessibilità.
