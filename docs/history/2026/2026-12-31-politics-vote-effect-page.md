# VE-04 — Pagina autonoma dell'effetto del voto

Implementata la pagina statica `/politics/vote-effect/` del
[piano](../../tasks/politics-vote-effect.md), usando il motore VE-03 senza
richiedere risultati ordinari precedenti. La home offre un ingresso diretto;
editor e risultati trasferiscono una copia indipendente rispettivamente dello
scenario corrente e di quello eseguito. Sono disponibili import di scenario e
lettura del draft, senza modificare il draft o gli archivi ordinari.

Il numero di simulazioni dell'analisi è indipendente dallo scenario sorgente:
1.000 iniziale, senza minimo di 1.000. L'intervento congiunto è predefinito nei
rinnovi congiunti; le corrispondenze geografiche precompilano il secondo collegio
soltanto quando sono certificate. Incremento automatico con $K=10$ o manuale in
potenze intere di dieci, sempre comune a liste e simulazioni, conservano i limiti
VE-01 e l'intervento legale VE-02.

## Architettura e comportamento

- `inspection.ts` valida scenario e metadata esatti nel worker, senza caricare
  chunk dei voti, fare fitting o scrutini. Il nuovo RPC `index` restituisce
  riepiloghi senza espandere le statistiche di tutte le sessioni salvate.
- Un controller TypeScript governa gli eventi della pagina, la cancellazione,
  le risposte superate e la persistenza locale. I componenti Svelte usano runes
  e callback, senza mutare stato dentro `$effect`. L'avvio esplicito chiama
  preparazione e analisi; lettura e modifiche alle valutazioni non le chiamano.
  Il cambio di risultato o l'apertura di una nuova analisi azzerano i contatori
  della precedente operazione. Risposte tardive al cambio di memoria dopo la
  navigazione non modificano URL o impostazioni della nuova pagina.
- La pagina conserva impostazioni e valutazioni con una chiave localStorage
  propria. Il proprietario locale stabile dell'indice è indipendente dal draft.
  Le sessioni in IndexedDB possiedono scenario, checkpoint e aggregati; il
  parametro URL identifica soltanto una sessione di quel browser. Un ID assente
  rimane un errore esplicito, senza risultati sostitutivi.
- Annullamento e quota mantengono il prefisso durevole. La ripresa mantiene
  configurazione e $N$ del risultato, anche se il modulo della prossima analisi
  è stato modificato. La memoria temporanea richiede una scelta esplicita e
  conserva la precedente copia durevole.
- Helper di presentazione producono righe per lista/ambito, le tre misure,
  $E[\delta]/h$, conteggi e copertura. Gli esiti ignoti restano nel denominatore
  richiesto; i loro limiti sono distinti dall'incertezza Monte Carlo. Quattro
  eventi sono mostrati senza una soglia di esclusione. Zero eventi non è
  presentato come prova di probabilità reale nulla.
- Le valutazioni da −2 a +2 producono punteggi nazionali e componenti per camera
  su unità disgiunte, senza nuovi calcoli worker o graduatorie certificate.
  Nel caso congiunto il denominatore rimane $h$.
- Il CSV passa dagli helper tabellari e dalle utility comuni di export; il
  download Blob è condiviso anche con il workspace ordinario. La diagnostica
  delle simulazioni viene letta in pagine da 32 ID. Le tabelle hanno un'area
  scorrevole e raggiungibile da tastiera, senza overflow dell'intera pagina.

## Verifica

Evidenze locali complete in `data/derived/vote-effect-ve04/`, escluse da Git.
Da `web/`:

- `npm run test:vote-effect -- --reporter=json --outputFile=../data/derived/vote-effect-ve04/unit.summary.json`:
  **120 test passati, zero fallimenti**. Comprendono le quattro coppie
  legge/modello, il controller, la lettura senza fitting, le misure e il CSV.
- `npm run test:vote-effect:ui -- --max-failures=1`: **8 test passati**, zero
  fallimenti o skip, circa 101 secondi. Worker reali sulle quattro coppie con
  due simulazioni; risposte controllate per quota, annullamento e sessione
  assente; prova reale di handoff da editor e risultato ordinario. Verificati
  refresh, preferenze, CSV, rilascio del worker, tastiera e viewport 360×800.
- `npm run check`: **zero errori e zero avvisi** sulla revisione finale.
- `npm run check:data`: superato, anche dopo l'integrazione dei runner nel gate.
- `BASE_PATH=/elezioni npm run build`: build statica riuscita, con
  `build/politics/vote-effect/index.html`.
- `BASE_PATH=/elezioni VE04_PREBUILT=1 npm run test:vote-effect:ui -- --max-failures=1`:
  **8 test passati**, zero fallimenti o skip, circa 43 secondi sull'ultima revisione, usando soltanto
  i file compilati. Include accesso diretto, refresh e worker con base path.
  Screenshot desktop e mobile salvati negli artefatti della suite e ispezionati.
- `BASE_PATH=/elezioni npm run test:vote-effect:browser -- --max-failures=1`:
  **2 test passati**, zero fallimenti o skip, circa 31 secondi. Report
  `runtime.base.summary.json` nella cartella di evidenze VE-04.
- Svelte MCP: nessun problema o suggerimento sui componenti nuovi e modificati.

Le prime prove hanno rilevato selettori accessibili non precisi nei controlli
con etichette implicite: sostituiti con associazioni native `for`/`id`. Un
successivo timeout all'apertura a freddo aveva ancora richieste dei moduli Vite
in corso, senza errori JavaScript. Il timeout delle asserzioni di questa suite
è ora 30 secondi, senza retry né modifiche ai criteri numerici o legali. Report,
log e tracce del tentativo a freddo restano in `browser.cold-start.*` e
`browser-cold-start-artifacts/`; le prove pulite terminano con codice 0.

Verificata anche la composizione del gate: la prova runtime VE-03 importa
moduli TypeScript attraverso Vite e richiede il proprio server di sviluppo.
`playwright.config.ts` la separa dalle prove statiche;
`scripts/acceptance/reform.ts` esegue esplicitamente il suo runner dedicato prima
delle build e ne valida il report con gli stessi criteri delle altre prove.
I nuovi otto casi della pagina restano nella suite statica ordinaria. Il gate
completo non è stato lanciato: l'integrazione non costituisce un esito di
accettazione nazionale.

## Limiti

Le fixture browser sono ridotte e non dimostrano tempi o memoria su dati
nazionali. Non sono state lanciate campagne lunghe: VE-05 resta da implementare
e consegnare a Luca per l'esecuzione. Non sono inclusi import/export portabili
strutturati dell'analisi; il CSV serve alla consultazione tabellare. Non sono
stati modificati leggi, generatori, criteri di accettazione o schemi degli
archivi ordinari. Uso e comandi correnti sono nella
[guida operativa](../../politics-vote-effect-runtime.md).
