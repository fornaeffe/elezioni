# VE-03: preparazione autonoma, worker e ripresa

Implementato il codice di VE-03 del
[piano](../../tasks/politics-vote-effect.md), senza introdurre ancora la pagina
VE-04. Il [contratto operativo](../../politics-vote-effect-runtime.md) descrive
API, persistenza, errori e limiti.

## Scelte e modifiche

- L'analisi parte da uno scenario valido e dal proprio $N$, senza risultato
  ordinario né checkpoint obbligatorio. Un worker ordinario prepara asset e
  fitting; i compute worker dell'analisi ricevono input compatti verificati.
  Il cambio del solo $N$ riusa gli stage compatibili, mantenendo invariata la
  validazione dei checkpoint portabili contro il loro scenario originale.
- La pianificazione percorre gli ID richiesti e sceglie un unico $h$. Il secondo
  passaggio rigenera gli stessi input, esegue il base ordinario e tutte le
  alternative in sequenza. Non vengono salvati risultati legali completi né
  ricostruite campagne ordinarie ridondanti. Errori, avvisi e tempi restano
  associati alla fase, all'ID originale e all'eventuale lista modificata.
- Cache autonoma IndexedDB con checkpoint posseduto dalla sessione, commit
  atomici per ID, revisioni compare-and-swap, catena delle evidenze e stato
  compatto di planner/aggregatore. Configurazione e checkpoint immutabili sono
  scritti una sola volta; i commit non riscrivono né ricalcolano l'hash di
  scenario, catalogo e layout. Ripresa, consultazione paginata, eliminazione
  e copia esplicita in memoria temporanea non dipendono da draft o risultati
  ordinari. Gli errori di quota preservano il prefisso precedente.
- Estratto il pool ordinato comune, con ripresa da prefisso, conservando il
  comportamento del runner ordinario. La capacità dell'analisi aggiunge lo
  scratch del controfattuale. Chiusura del preparatore attendibile con fallback,
  annullamento cooperativo fra alternative, e rigetto dei messaggi superati.
- Aggiunta identità di implementazione dell'analisi su entrambi gli entry point.
  I test di ripresa M01 hanno evidenziato che una cache verificata può cambiare
  gli alias degli oggetti mantenendo identici i valori. Il binding di replay
  usa quindi l'identità dei contenuti; il binding del compute packet continua
  a verificare anche la struttura del grafo. L'impronta di replay è unica per
  l'analisi; gli hash per commit riguardano integrità delle evidenze e membership.

## Verifica ed evidenze locali

Evidenze complete in `data/derived/vote-effect-ve03/`, intenzionalmente non
versionate. Consultare prima i report selezionando conteggi e fallimenti.

- `focused.summary.json`: 106 test mirati passati, nessun fallimento. Coprono
  le quattro coppie, parità con il base ordinario e controfattuali, uno/più
  worker, ripresa M02 e M01 senza doppio conteggio, $N$ indipendente, riuso stage,
  checkpoint incompatibili, errori base/alternative e ID di generazione
  indisponibili, denominatore richiesto, quote, CAS, integrità e risposte tardive.
  Incluse le regressioni del pool ordinario e della chiusura del preparatore.
- `check.log`: `npm run check`, zero errori e zero warning.
  `check-data.log`: `npm run check:data`, esito positivo.
- `browser.summary.json` e `browser.base.summary.json`: asserzioni funzionali
  passate, comprese preparazione M02, worker reali, annullamento, refresh/ripresa,
  paginazione delle evidenze, IndexedDB, rollback per quota, revisioni, copia
  temporanea ed eliminazione, alla radice e sotto `/elezioni`.

**Limite operativo rilevato nella verifica iniziale:** il runner browser restituisce codice 1 per due
errori di teardown fuori dai test: il processo worker Playwright non termina
dopo lo stop. Le asserzioni dei test risultano passate; non si dichiara un esito
browser pulito. `browser.environment.summary.json` riproduce lo stesso blocco
con una pagina HTML vuota, senza worker dell'analisi. Il fenomeno è stato
osservato sia con Chrome locale sia con lo headless shell Playwright installato.
Il primo report Chrome conserva il timeout ordinario di 300.000 ms; i successivi
controlli diagnostici usano `PWTEST_CHILD_PROCESS_TIMEOUT=10000` per abbreviare
la sola attesa di uscita, mantenendo errori e codice di fallimento nei report.
Log: `browser*.log`; prima evidenza: `browser.chrome-teardown.summary.json`.
Il checkbox di verifica browser nel piano è rimasto aperto fino alla successiva
[diagnosi dei permessi di Temp](2026-12-31-playwright-windows-temp-acl.md), che ha
ottenuto esiti puliti senza modificare Playwright o i test, usando una directory
temporanea con normali ACL ereditabili. Il ripristino dei permessi globali di
Temp è stato poi comunicato dall'utente e verificato: la suite passa anche
nell'ambiente standard alla radice e sotto `/elezioni`, senza override dei
percorsi temporanei o dei timeout. Evidenze nella sezione di verifica successiva
della diagnosi.

Non eseguite campagne lunghe, rigenerazioni di dati o accettazione nazionale.
La stima di memoria, il costo degli scrutini e la latenza massima di annullamento
richiedono le misure VE-05 con Luca. Gli schemi ordinari dei risultati e degli
archivi restano invariati; la UI dedicata appartiene a VE-04.
