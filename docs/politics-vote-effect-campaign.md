# Campagna iniziale dell'effetto del voto (VE-05)

Questa fase prepara una sola misura nazionale: riforma/M02, scenario authored
default, rinnovo congiunto, 1.000 simulazioni, 4 worker. Destinazioni:
`camera:P:080001` e `senato:P:080001`, Emilia-Romagna P01 in ciascun ramo.
Incremento automatico con $K=10$, ricalcolato rispettando i limiti comuni. Il
report confronta il valore con il 1.000 osservato da Luca senza imporlo.

Luca ha riferito completamento e uso dei risultati in circa cinque ore con
quattro worker e un blocco per memoria con otto. La campagna parte da un profilo
Chrome nuovo: fitting/cache e durata informale della prova precedente possono
differire. Le nuove misure, con scenario e identità del codice salvati, saranno
il riferimento per le ottimizzazioni. Non viene avviata una seconda esecuzione
ordinaria: il base è già misurato all'interno di ogni confronto.

## Esecuzione manuale

Da `web/`, con Node, dipendenze, Chrome e dati di produzione preparati:

```powershell
npm run benchmark:vote-effect
```

Il comando crea una nuova sottocartella `baseline-<data>-<pid>` in
`data/derived/vote-effect-resources/`, stampa il percorso della summary,
costruisce il sito con base `/elezioni` e avvia la pagina reale sul server
statico alla porta 4195. Non utilizza il profilo Chrome personale. Mantieni il
laptop acceso e impedisci la sospensione; esegui la campagna senza altri fit,
build o campagne in parallelo.

Il budget operativo predefinito è 12 ore, comprendendo ampio margine rispetto
alla durata riferita. Non costituisce un criterio di accettazione prestazionale.
Per scegliere directory radice e budget (positivo, massimo 48 ore):

```powershell
$env:VE_RESOURCE_OUTPUT = '../data/derived/vote-effect-baseline-review'
$env:VE_RESOURCE_TIMEOUT_HOURS = '12'
npm run benchmark:vote-effect
Remove-Item Env:VE_RESOURCE_OUTPUT, Env:VE_RESOURCE_TIMEOUT_HOURS
```

Ogni invocazione crea un nuovo tentativo: non riprende o sovrascrive una campagna
precedente e non ritenta gli ID falliti. Il runner attuale esegue soltanto la
coppia richiesta. Per controllare l'impianto su una fixture ridotta:

```powershell
npm run benchmark:vote-effect:smoke
```

Lo smoke usa due ID riforma/M02 e un worker, con risorse sintetiche intercettate,
lo stesso bundle statico e gli stessi canali di misura/esportazione. Ha un budget
di due minuti oltre alla build e non è evidenza di prestazione nazionale.

Per verificare invece il caricamento dello **scenario nazionale reale**, dei
suoi asset e dei due collegi, senza avviare fitting, generazione o scrutini:

```powershell
npm run benchmark:vote-effect:preflight
```

Il preflight crea una directory `preflight-*`, usa la configurazione da 1.000 ID
e quattro worker, ma si ferma prima di premere «Avvia analisi». La summary riporta
`preflight: true`: il suo completamento certifica il solo controllo d'avvio.
Il benchmark completo esegue gli stessi controlli di inizializzazione e import
prima di iniziare il calcolo. Attende sia la risposta RPC sia l'abilitazione del
controllo, senza importare sul campo ancora disabilitato durante il caricamento
dell'indice IndexedDB. Un errore interrompe subito l'attesa con la diagnostica
originale e una fotografia compatta dello stato, salvata in `setupDiagnostic`.

## Evidenze e lettura

Inizia da **`campaign.summary.json`**, il cui percorso viene stampato dal runner.
Comunica quel percorso all'agente per la revisione. La summary conserva stato,
codice/build, fase, worker effettivi, $h$, copertura disponibile, memoria
campionata, conteggi di eventi/diagnostica e percorsi delle evidenze complete.
Gli errori d'avvio sono presenti anche nella summary come `operationError`,
con azione RPC e stato della pagina in `setupDiagnostic`.

| File | Contenuto |
| --- | --- |
| `campaign.json` | Ricevuta con tempi per fase, capacità stimata, riuso preparatorio, distribuzioni dei tempi dei worker, membership degli ID esportati e diagnostica per fase/lista. |
| `samples.jsonl` | Campioni circa ogni cinque secondi: progresso, metriche del coordinatore, processi Chrome/PID/tipo/CPU, memoria privata e working set, RAM libera/totale di Windows. |
| `evidence.jsonl` | Evidenze complete per ID, in pagine da 32: hash, avvisi/errori originali e tempi, comprese perturbazione e scrutinio per lista. |
| `scenario.json` | Scenario preciso, con seed e pin dei dati, usato dalla campagna. |
| `analysis.json` | Vista del risultato e conteggi di eventi per lista, destinatario e ambito, con copertura/esiti ignoti. |
| `analysis.csv` | Export tabellare attraverso le utility comuni, con valutazioni neutrali. |
| `build.log`, `browser.log`, `playwright.json` | Output completi e risultato strutturato del runner, comprese eccezioni e fallimenti. |
| `chrome-profile/` | Profilo separato persistente, compresi checkpoint, aggregati ed evidenze in IndexedDB. |

La console mostra fase e contatori reali al cambio di fase e circa ogni minuto,
memoria, esito e percorsi. I report vengono aggiornati ogni circa trenta secondi;
i campioni sono aggiunti subito alla timeline. Un arresto forzato può lasciare
`running` nell'ultima summary: non equivale a completamento. Il profilo conserva
il prefisso durevole; il runner tenta di esportarlo dopo un errore quando il
browser risponde. Gli ID in `exportedMembership` sono soltanto quelli esportati,
non una stima del prefisso che potrebbe essere ancora presente nel profilo.

Non cancellare profilo o report prima della revisione. Non avviare un nuovo
tentativo per sostituire errori legali. La chiusura del server a fine prova non
elimina il profilo; la consultazione successiva richiede la stessa origine
(`http://127.0.0.1:4195/elezioni`) e la medesima build. Il profilo non è un
archivio portabile dell'analisi.

## Interpretazione delle misure

- Preparazione e chiamata di analisi sono durate osservate dal client. Tempi
  di pianificazione/analisi del pool includono inizializzazione e commit.
  Inizializzazione, aggregazione, sigilli e storage descrivono sottofasi del
  coordinatore, non tempi da sommare di nuovo al totale. Storage misura i commit
  del ciclo; creazione della sessione e materializzazione finale restano nel
  tempo complessivo della chiamata.
- I tempi per ID/lista sono durate di lavoro locali ai worker. Le loro somme
  possono superare il tempo trascorso con quattro worker: non sono CPU time né
  una scomposizione additiva del tempo totale. Mediana, p95 e massimo aiutano a
  individuare code lunghe. Le vecchie misure aggregate rimangono disponibili;
  quelle dettagliate separano voti, assemblaggio, conteggi fisici, perturbazione
  e scrutinio. La strumentazione non cambia seed, input o algoritmi.
- Memoria privata dell'intero browser isolato e dei renderer, working set e RAM
  libera sono campionati. Possono sfuggire picchi brevi; working set condivisi
  possono sovrapporsi. L'insieme dei processi è riportato per campione.
  Il campionamento copre l'avvio del calcolo fino alla risposta dell'analisi;
  lettura ed esportazione successive sono cronometrate separatamente.
  Il budget dichiarato dal planner resta una stima distinta dalla RAM libera.
- La dimensione dell'origine viene da `navigator.storage.estimate()`. Per store
  sono contati record e payload logico di stringhe/numeri/buffer, senza espandere
  il checkpoint numerico in JSON. Non sono byte esatti su disco per database.
- `completed` certifica la conclusione della **misura**: tutti gli ID e le fasi
  richieste, worker attesi, assenza di errori infrastrutturali/page error. Errori
  legali, risultati parziali, esiti ignoti e conteggi di pochi eventi rimangono
  nelle evidenze; la campagna non li riclassifica in elezioni riuscite e non
  sostituisce il gate legale finale.

La baseline è ininterrotta: non misura latenza di annullamento/ripresa, non avvia
una seconda campagna e non acquisisce profili CPU a livello di funzione per
cinque ore. Questi approfondimenti appartengono alla ricerca VE-06, guidata da
questa ricevuta. Seguiranno revisione UI con Luca (VE-07) e campagne finali sulle
quattro combinazioni (VE-08), secondo il [piano](tasks/politics-vote-effect.md).

VE-06 dispone ora di un [replay diagnostico limitato a 1–5 ID](politics-vote-effect-optimizations.md#misure-e-verifica),
con h esplicito, N dello snapshot invariato, CPU/allocazioni e confronto delle
impronte degli input/esiti. È distinto da questa campagna browser. Dopo le
ottimizzazioni Luca può rilanciare il comando nazionale qui documentato per
confrontare tempo e RAM; non dedurre quei valori dai replay Node.
