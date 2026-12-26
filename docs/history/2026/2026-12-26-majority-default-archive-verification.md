# Verifica AVS + PD + M5S sull’archivio di default

Luca ha segnalato l’assenza della terna da
`data/completed-runs/2026-12-26-default.json.gz`, con e senza vincolo sulle
coalizioni. Durante la verifica ha confermato che riavviando il server di
sviluppo la combinazione compare su `http://localhost:5173/politics/`.
Il ripristino dopo il riavvio è riportato dall’utente; non è stato identificato
se il codice precedente fosse mantenuto dal server, dal worker o dalla pagina.

## Verifica indipendente

Letto l’archivio originale in streaming, senza modificarlo o rigenerare
simulazioni. Estratti soltanto header e 74.000 osservazioni nazionali di
`Reform statistical series v1`; nessun caricamento integrale dell’archivio
decompresso e nessuna importazione dello stato di fitting.

Su 1.000 simulazioni richieste, con esiti esatti per tutte le unità della terna:

- Camera: 664 successi, probabilità 66,4%, mediana 203 seggi;
- Senato: 704 successi, probabilità 70,4%, mediana 105 seggi;
- Camera–Senato contemporaneamente: 657 successi, probabilità 65,7%;
- ciascuna delle tre coppie: zero successi congiunti.

La terna è quindi minima al livello del 50%. Tutte le sue liste appartengono
alla stessa coalizione: il vincolo sugli accordi misti non la esclude.

Il motore corrente trova la terna e la emette progressivamente con entrambe
le impostazioni. Con il vincolo trova tre nuclei; senza, duemila. La terna è
la prima radice delle famiglie in entrambi i casi, non un rinforzo nascosto.

Verificato anche il percorso IndexedDB → statistiche → RPC → worker usando
le osservazioni estratte, in Chromium con origine e record temporanei isolati.
Calcolo manuale e ricerca restituiscono gli stessi conteggi; entrambe le
ricerche si completano ed emettono la terna. Record temporaneo eliminato e
browser diagnostico chiuso. Nessuna correzione del codice applicativo o modifica
ai criteri della ricerca necessaria; nessuna campagna di accettazione rilanciata.

Script diagnostici e risultati completi in
[`data/derived/majority-archive-diagnosis/`](../../../data/derived/majority-archive-diagnosis/):
`inspection.json`, `search.summary.json`, `stored.summary.json` e relativi log.
Le copie estratte sono artefatti diagnostici locali, non nuovi input di produzione.
