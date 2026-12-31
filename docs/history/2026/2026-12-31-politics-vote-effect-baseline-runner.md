# VE-05 — Runner della prima baseline riforma/M02 e sequenza successiva

Luca ha riferito una prima analisi completa e utilizzabile: riforma/M02,
scenario default, 1.000 simulazioni e quattro worker, intervento congiunto su
Emilia-Romagna P01 alla Camera e al Senato, incremento automatico calcolato pari
a 1.000. Durata indicativa di cinque ore; con otto worker ha osservato un blocco
per memoria insufficiente. Queste sono osservazioni dell'utente, non misure
acquisite dal nuovo runner e non una diagnosi del collo di bottiglia.

## Consegna

Predisposta **una sola** campagna nazionale, da lanciare manualmente con
`npm run benchmark:vote-effect` da `web/`. Conserva lo scenario authored e i
seed, cambia soltanto numero di simulazioni e policy dei worker, sceglie i due
P01 esatti e richiede h automatico. Il valore viene ricalcolato e confrontato
con quello riferito, senza fissarlo. Non avvia altre coppie, prove a otto worker
o un'esecuzione ordinaria supplementare. Il tempo del base è già misurato negli
stessi confronti. Budget operativo iniziale di dodici ore, configurabile: non
è un nuovo criterio di prestazione o accettazione legale.

Il runner costruisce la versione statica sotto `/elezioni`, usa la pagina e il
suo worker reali e osserva le RPC senza sostituire il controller. Un profilo
Chrome separato, persistente e nuovo per tentativo conserva gli aggregati,
checkpoint ed evidenze anche dopo la chiusura del test. Directory distinte
impediscono la sovrascrittura dei tentativi. Le impostazioni del browser
personale e i suoi risultati non sono utilizzati.

`campaign.summary.json` indicizza ricevuta completa, timeline di memoria e
progresso, evidenze per ID/lista, scenario, risultato, CSV, log, report Playwright
e profilo. Campionamento circa ogni cinque secondi, ricevute circa ogni trenta,
console al cambio di fase e circa ogni minuto. Il runner registra identità Git
(incluse modifiche presenti), binding effettivo nel risultato, capacità/riuso,
worker per fase, RAM libera e processi Chrome con memoria/CPU. Dimensione
dell'origine e payload logico degli store sono stime dichiarate, non dimensioni
esatte del database su disco. Gli errori conservano codici e diagnostica; dopo
un errore viene tentata la lettura del prefisso, senza retry degli ID né cambio
automatico di persistenza.

## Strumentazione del motore

Il generatore comune accetta un osservatore facoltativo di durata per separare
voti e assemblaggio legale, mantenendo lo stesso valore restituito. L'analisi
misura anche conteggi fisici, scrutinio base, perturbazione e scrutinio per
lista. Questi pochi contatori vengono aggiunti alle evidenze, senza salvare
voti o input legali. `work` resta facoltativo per le sessioni precedenti.

Le notifiche espongono metriche del coordinatore per invocazione: pool e worker
effettivi, inizializzazione, aggregazione per ID, sigilli e commit. Le durate del
pool e le somme dei tempi dei worker sono distinte e possono sovrapporsi: non
sono una scomposizione additiva del tempo totale. I vecchi contatori rimangono
disponibili. Non sono stati modificati algoritmi, seed, sorteggi, schemi degli
archivi ordinari o criteri legali.

## Verifica e limiti

- `npm run test:vote-effect`: **120 test passati**, compresa la parità del base
  e dei controfattuali sulle quattro coppie con la nuova strumentazione, i
  contatori per fase e le durate dettagliate.
- Test mirati `scripts/acceptance/vote-effect-campaign.test.ts`: **5 passati**;
  configurazione della singola baseline, isolamento dello smoke, scenario
  invariato, distribuzioni, membership fallita, dati assenti e pochi eventi.
- `npm run check`: zero errori e avvisi; `npm run check:data`: superato.
- `npm run benchmark:vote-effect:smoke`: build statica e prova browser su due
  ID con un worker, lettura/verifica della sessione, esportazione di entrambe le
  fasi, CSV, campioni Windows e stima degli store. Evidenze sotto
  `data/derived/vote-effect-resources/smoke-*`; log e JSON delle verifiche mirate
  sotto `data/derived/vote-effect-ve05-development/`.

L'ultimo smoke completo è
`smoke-2026-12-31T18-20-57-480Z-3024/campaign.summary.json`: stato `completed`,
2/2 ID di pianificazione e analisi esportati, un worker per fase, zero errori
della pagina e zero gruppi di errori nelle evidenze; sei gruppi di avvisi
conservati. Il test browser termina con codice 0 in circa 26 secondi, dopo una
build di circa 47 secondi. Questi tempi descrivono soltanto la fixture.

Il primo smoke ha rilevato che `pwsh.exe` non è installato su questa macchina.
Il nuovo campionatore usa Windows PowerShell, presente nel sistema, e verifica
le misure prima del fitting. Il tentativo fallito, con summary, report e profilo,
resta in `smoke-2026-12-31T18-13-49-240Z-1300/`; non è stato sovrascritto.

La campagna nazionale **non è stata eseguita dall'agente**. I tempi e la memoria
dello smoke non dimostrano prestazioni nazionali. La misura ininterrotta non
include prove separate di latenza di annullamento/ripresa o profili CPU a livello
di funzione; quei campi restano null con motivazione. Le prove funzionali
continuano a verificare annullamento e ripresa. Errori legali, esiti ignoti e
risultati parziali restano nelle evidenze; il completamento della misura non
li riclassifica in elezioni complete e non sostituisce il gate legale finale.

Aggiornati [piano](../../tasks/politics-vote-effect.md), TODO e guide nell'ordine
richiesto: VE-05 esecuzione/revisione della sola baseline con Luca; VE-06 ricerca
e implementazione di ottimizzazioni nell'analisi, nella generazione dei voti e
nello scrutinio; VE-07 miglioramenti UI dalla valutazione manuale di Luca;
VE-08 campagne finali sulle quattro combinazioni. Comandi e interpretazione
delle evidenze nella [guida della campagna](../../politics-vote-effect-campaign.md).
