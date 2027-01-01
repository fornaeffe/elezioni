# VE-06: ottimizzazioni e stima preliminare di h

## Decisioni e confini

Il lavoro parte dalla [baseline VE-05](history/2027/2027-01-01-vote-effect-baseline-review.md).
Le ottimizzazioni del dominio restano nei moduli condivisi da `/politics` e
`/politics/vote-effect`: validazione riforma, recupero dei seggi, metadati,
schema JSON e flussi numerici M02. Il secondo percorso non ha un proprio
scrutinio semplificato. Non cambiano legge, fallback, sorteggi, distribuzioni,
membership degli ID, checkpoint portabili o formati dei risultati ordinari.

La pianificazione esatta resta un passaggio su tutti gli ID. Saltare
l'assemblaggio potrebbe dichiarare generabile un input che fallisce per
candidature, preferenze o override; i soli conteggi del generatore non
certificano lo stesso perimetro di disponibilità. Non si conservano gli input
completi fra le due fasi e non si saltano alternative prive di eventi osservati.

## Stima centrale prima dell'avvio

Luca ha scelto di aggiungere una stima centrale preliminare dopo aver distinto
questa quantità dall'attesa matematica. Non è stato sostituito il planner con
un'attesa approssimata non dichiarata.

Non è disponibile un calcolo chiuso dell'attesa locale per tutti i percorsi
dei modelli attuali: M01 normalizza trasformazioni logistiche casuali; M02
combina posteriori, campi, interventi, trasporto fra Camere e condizionamento
sulle candidature. In generale $E[f(X)]\ne f(E[X])$. Il fatto che alcune
transizioni Beta conservino la media prima delle trasformazioni successive
non basta a ricavare l'attesa dei voti fisici locali. Integrare numericamente
l'intero modello sarebbe un altro problema di calcolo e accuratezza.

Inoltre un'attesa, anche esatta, non determina
$\min_s\lfloor\alpha V_{s,c}\rfloor$ né $\min_s(E_{s,c}-V_{s,c})$.
Eliminare il controllo su tutti gli ID richiederebbe cambiare la politica dei
limiti comuni. Non si usano limiti medi come se fossero una garanzia.

Il pulsante **Stima h senza simulazioni** prepara esplicitamente il modello:
M02 può richiedere il fitting ordinario, con il suo seed e i controlli usuali.
Non genera voti, candidati, preferenze o scrutini simulati. La stima successiva
non estrae innovazioni casuali:

- M01 usa il supporto municipale preparato senza shock e arrotondamenti a
  resti maggiori con pareggi stabili, riutilizzando l'aggregazione geografica e
  i vincoli di candidature/capacità del generatore ordinario.
- M02 proietta la superficie centrale già calcolata dalla preparazione:
  medie posteriori alla data di riferimento, rumore dei profili nullo,
  riferimenti espliciti e candidature fisiche effettive. Non ricostruisce da
  capo gli elettorati, che hanno pareggi a seed fisso nella preparazione comune.
  Non avanza questa superficie lungo l'orizzonte futuro: è un valore centrale
  di riferimento, non la previsione media delle elezioni future.
- Gli override di voto riforma sostituiscono i conteggi centrali interessati.
  Bonus-only e candidate-only sono contati correttamente; i totali dei candidati
  non si sommano di nuovo ai voti delle liste collegate. TAA non è una seconda
  scheda fisica. Gli input di scrutinio non ricevono mai conteggi frazionari.

La formula usa il numero richiesto $N$, i seggi legali e $K=10$, con le stesse
potenze intere di dieci. I limiti applicati alla stima sono anch'essi soltanto
centrali. **h stimato = 0** indica assenza di margine nella proiezione centrale,
non un piano bloccato né un incremento eseguibile. La UI espone la scala prima
dei limiti e il carattere preliminare del suggerimento; h definitivo può cambiare.

Cambiare destinazioni, modalità o $N$ ricalcola il suggerimento in memoria,
senza fitting o simulazioni. Avviare con lo stesso scenario e $N$ riusa la
preparazione del worker già posseduta; cambi di scenario, ripresa, consumo della
preparazione o cambio dello storage invalidano questo riuso. La stima non crea
una sessione, non cambia il risultato visualizzato e non sopravvive al refresh.

## Interventi condivisi

`validateReformScrutinyInput` restituisce una copia ricorsivamente immutabile.
Un certificato locale in `WeakSet` permette allo scrutinio di riconoscere quel
preciso input senza un altro controllo/copia completo. Un semplice cast, un
flag serializzato o `Object.freeze` del chiamante non costituiscono un certificato.
Una copia JSON o worker perde il certificato e viene validata normalmente.

Le perturbazioni possono condividere soltanto i sottoalberi immutabili già
posseduti dal validatore. Ogni nuovo conteggio e certificato di preferenze resta
validato. Una prova debole, indicizzata per il catalogo immutabile dei candidati,
riusa i controlli statici soltanto se tutti gli altri campi invarianti coincidono
per identità, incluse le candidature delle liste. Ogni campo aggiunto al contratto
invalida conservativamente il confronto, salvo le sole sezioni voti/preferenze.
La verifica completa conserva l'ordine diagnostico originario. Nessuna cache
forte trattiene tutti gli input della campagna.

Il recupero iniziale indicizza collegi e figure e calcola le graduatorie di
preferenze una sola volta per chiamata. Candidati occupati, prenotazioni e scelte
di percorso rimangono valutati per seggio/round. Il controllo pubblico continua
a rifiutare figure multiple o mancanti. Non vengono anticipati sorteggi di rami
non scelti. La metadata deduplica anche per identità la provenienza già vista.

Gli schemi JSON compilano una volta gli elenchi dei campi. M02 mantiene gli stessi
quattro indirizzi RNG di ciascun contesto, inizializzati pigramente senza `Map`
e senza ricreare le chiavi per ogni scalare; ordine e valori dei draw restano uguali.
Il guadagno end-to-end del solo intervento RNG non è isolato dalle altre modifiche.
La preparazione comune inserisce nella cache per stage anche gli stati numerici
ripristinati e verificati, conservando il riuso quando un worker nuovo prepara
prima lo scenario originale del checkpoint e poi un target con N differente.

## WebAssembly e alternative

La decisione attuale è **mantenere TypeScript e worker**, correggendo prima
l'organizzazione del lavoro. I profili attribuiscono molto costo a copie,
validazioni, scansioni e serializzazione: trasferire queste stesse operazioni
a un altro runtime non elimina la duplicazione.

Wasm è un candidato per kernel numerici densi di proiezione/fitting con input
già in array, dopo un profilo residuo specifico. La sua memoria lineare può essere
condivisa con JS attraverso buffer; gli oggetti di scrutinio richiederebbero
invece una rappresentazione dedicata o accessi al runtime ospite. Questi sono
costi progettuali da misurare, non accelerazioni garantite.
Fonti: [API e memoria Wasm](https://webassembly.org/getting-started/js-api/),
[tipi e riferimenti](https://developer.mozilla.org/en-US/docs/WebAssembly/Guides/Understanding_the_text_format).

Un port completo dello scrutinio duplicherebbe inizialmente comunicazioni
legali, aritmetica esatta, diagnostica e politiche dei sorteggi. La verifica
richiederebbe parità puntuale, inclusi casi limite e ordini RNG, e la nuova
toolchain andrebbe mantenuta. Un kernel numerico isolato resta una possibile
ricerca successiva; prima occorre includere marshaling e memoria nel confronto.
WebGPU/SIMD richiederebbero anche di verificare precisione e ordine delle somme:
non sono sostituzioni trasparenti dei conteggi e delle frazioni legali.

Wasm non aumenta da solo il parallelismo: i worker esistono già. Memoria Wasm
condivisa fra thread comporta gli stessi requisiti di isolamento dell'origine
di `SharedArrayBuffer`; non è necessaria per Wasm a singolo thread in un worker.
Non viene introdotta una dipendenza da tale isolamento nell'hosting statico.
Fonte: [SharedArrayBuffer e isolamento](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SharedArrayBuffer).

## Misure e verifica

Il [profilatore mirato](../web/scripts/acceptance/vote-effect-profile.ts) accetta
da uno a cinque ID, conserva lo snapshot e richiede h esplicito: il sottoinsieme
diagnostico non ridefinisce $N$. Salva prima `profile.summary.json`, poi CPU,
allocazioni campionate, GC, tempi per fase/lista e impronte degli input/esiti
completi. Il confronto verifica anche tutte le alternative, non soltanto gli
eletti. Un errore resta errore; non si estraggono sostituti.

È un singolo processo Node, con overhead dell'Inspector e delle impronte:
non misura IPC browser o attese IndexedDB. I tempi di clone di trasporto/hash
sono misure separate su payload preparati. Per IndexedDB, memoria browser e
pool restano i contatori e le evidenze VE-05; non vengono inventate nuove misure.
Il sampling heap stima allocazioni, non RAM trattenuta o picco del pool.
La history riporta i confronti eseguiti e distingue i campioni concorrenti.

Il budget dei worker resta invariato. Quattro è il riferimento nazionale
misurato; il blocco con otto non viene ripetuto. Occorre la nuova campagna di
Luca per misurare tempi e RAM del browser dopo gli interventi, senza dedurli
proporzionalmente dai due ID diagnostici.

Da `web/`, il replay mirato si esegue con:

```powershell
npm run benchmark:vote-effect:profile -- --scenario ../data/derived/vote-effect-resources/baseline-2026-12-31T23-55-21-200Z-9352/scenario.json --output ../data/derived/ve06-replay --ids 1,2 --h 1000
node --import tsx scripts/acceptance/vote-effect-profile-report.ts ../data/derived/vote-effect-profile-before ../data/derived/ve06-replay ../data/derived/ve06-replay/comparison.summary.json
```

Il profilo si può aprire nei DevTools. Usare una directory nuova e non avviare
altri test/build durante le misure. La campagna lunga, da far lanciare a Luca,
rimane `npm run benchmark:vote-effect`: stesso default riforma/M02, 1.000 ID,
quattro worker, h automatico. Se h cambia, registrarlo e non confondere quel
risultato con un replay a h fisso. VE-08 resta il gate finale sulle quattro coppie.
