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
Luca dopo ogni gruppo di interventi per misurare tempi e RAM del browser, senza
dedurli proporzionalmente dai due ID diagnostici. La prima campagna post-VE-06
è stata eseguita e [revisionata il 2 gennaio](history/2027/2027-01-02-vote-effect-performance-review.md).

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

## Proposte successive

Revisione del 2 gennaio 2027, dopo la prima campagna post-VE-06.

Luca consente ora risultati diversi dalle vecchie implementazioni, purché il
modello teorico, la legge e le interpretazioni restino invariati e ogni nuova
esecuzione sia riproducibile con seed/versioni espliciti. Questo permette di
migliorare i campionatori e gli indirizzi RNG; non permette approssimazioni che
cambino la distribuzione, riduzione dei passi del campo o semplificazioni legali.
La priorità 1 è ora implementata; le successive restano proposte runtime.

La campagna passa da 7.979 a 5.753 secondi, circa **−27,9%**, sullo stesso
scenario, N=1.000, h=1.000 e quattro worker. Gli aggregati esportati coincidono.
Il lavoro cumulato residuo è generazione **41,65%**, scrutinio **40,25%**,
perturbazione/validazione **10,50%**, assemblaggio **7,26%**. Sono durate locali
che includono GC/descheduling, non quote dirette del tempo trascorso. La
pianificazione rimane a 22m34s; fitting e commit sono marginali rispetto al totale.

### Priorità 1 — Uniformi dirette e campionamento dei conteggi

Implementata e verificata il 2 gennaio: [decisioni, misure e limiti](history/2027/2027-01-02-independent-count-sampling.md).

`m02.ts` usa `independentForecastRandom` soltanto per i conteggi multinomiali
delle schede fisiche. Lo stream include esplicitamente ramo, seed, ID globale
e identità della cella, senza dipendere da worker, chunk o ordine di esecuzione.
Le uniformi aperte di `fitRandom` arrivano direttamente al campionatore, senza
normale/CDF né una componente comune del Senato moltiplicata per zero.
`forecastRandom` conserva la copula e le estrazioni esistenti negli altri contesti.

È adottato anche il campionatore binomiale esatto condiviso da multinomiali e
preferenze. Dopo riflessione su $p\leq 1/2$, per $np\leq30$ inverte i tempi
geometrici fra successi; oltre tale soglia usa rejection BTPE con accettazione
basata sul rapporto delle masse binomiali. L'inversione dei tempi evita
l'esaurimento numerico della CDF sottrattiva nelle code, senza tagliare il
supporto o ricampionare code oltre una soglia prefissata. Il
[BTPE di NumPy 2.4.0](https://github.com/numpy/numpy/blob/v2.4.0/numpy/random/src/distributions/distributions.c)
è stato studiato come riferimento: la nostra implementazione non conserva la
cache dell'ultima coppia $(n,p)$, che cambia a ogni categoria, e usa un rapporto
logaritmico con `log1p` e resti di Stirling per le distanze maggiori dal modo.
Non introduce normali o Poisson approssimate.

Restano $X\sim\mathrm{Binomiale}(n,p)$ e la decomposizione multinomiale tramite
binomiali condizionate: stessi parametri, zeri strutturali, totali interi e
indipendenza condizionata fra celle/Camere, entro l'aritmetica floating point.
Sommare componenti nelle liste e applicare lo scrutinio non cambia questa legge.
La distribuzione dei risultati finali resta quindi quella del modello, senza
pretendere le vecchie realizzazioni a seed uguale. Le preferenze usano lo stesso
campionatore e dichiarano la sua versione nella provenienza. Le identità degli
stream dei conteggi, del campionatore e della generazione fisica sono esplicite;
i digest transitivi esistenti impediscono di riprendere campagne di un altro build.

Il benchmark numerico riproducibile confronta copula + ricorsione Gamma/Beta,
uniformi dirette + vecchia ricorsione, e uniformi dirette + nuovo campionatore.
Su 600 multinomiali sintetiche a 18 categorie, nove ripetizioni dopo warmup:

| Elettori | Copula + ricorsione | Dirette + ricorsione | Dirette + inversione/BTPE |
| ---: | ---: | ---: | ---: |
| 100 | 14,74 ms | 4,50 ms | 4,09 ms |
| 10.000 | 45,79 ms | 13,16 ms | 3,29 ms |
| 1.000.000 | 102,21 ms | 30,85 ms | 3,21 ms |

Il vantaggio complessivo nel kernel è circa **3,6–31,9×**; la binomiale nuova
aggiunge circa **1,1–9,6×** alle sole uniformi dirette. I regimi sparsi già
campionati con tempi geometrici hanno guadagni minori o nessuno. Queste sono
misure sintetiche Node, includono la creazione degli stream e non misurano il
generatore completo, il browser o la RAM. Il precedente prototipo di sole
uniformi (3,70×) era anch'esso soltanto numerico.

Da `web/`, il confronto breve salva `profile.summary.json` in una directory nuova:

```powershell
node --import tsx scripts/acceptance/count-sampling-profile.ts
```

Luca ha eseguito la campagna nazionale dopo questi cambiamenti:
[revisione ed evidenze](history/2027/2027-01-02-independent-count-sampling.md#campagna-nazionale-eseguita-da-luca).
Stesso scenario, N=1.000, h automatico ancora 1.000 e quattro worker: il tempo
del riepilogo scende da **5.753,0 a 4.601,5 s (−20,0%)**, circa 19m12s in meno.
Pianificazione da 22m34s a 12m15s (−45,7%); analisi da 1h12m19s a 1h03m24s
(−12,3%). Tutti gli ID e le coppie sono esatti, senza errori registrati.
Il picco privato campionato di Chrome passa da 4,72 a 4,45 GiB; le mediane
nei quarti dell'analisi restano vicine a 3,8 GiB.

La generazione cumulata dei due passaggi scende da 9.310,0 a 4.412,3 s (−52,6%).
Le quote residue del lavoro dei worker sono ora **24,85% generazione**,
**52,00% scrutinio**, **13,67% perturbazione/validazione**, **9,04% assemblaggio**.
Sono durate locali sovrapposte, non quote dirette del tempo trascorso. Il
confronto riguarda campagne successive, con nuovi conteggi e senza isolamento
causale di ogni modifica. Gli aggregati cambiano, come consentito: non si
confrontano più impronte o aggregati pretendendo uguaglianza con le vecchie estrazioni.

### Priorità 2 — Non generare due volte gli stessi voti

La pianificazione già calcola i conteggi esatti, poi li scarta. Conservare su
disco **soltanto i conteggi aggregati e il trace necessario all'assemblaggio**,
con schema columnar, permette all'analisi di saltare la seconda generazione.
Nello scenario corrente ci sono 86 collegi fisici e 24 liste: una matrice densa
di conteggi a otto byte per 1.000 ID vale circa **15,75 MiB**, prima di elettorati,
viste derivate, trace e overhead. È un dimensionamento, non una misura del file.

Questa proposta non conserva mille input legali completi in RAM. La cache è
limitata per byte, suddivisa in chunk e legata a scenario/stage key, seed,
versione e ID. Candidati e preferenze vengono riassemblati dai medesimi conteggi
e seed; devono coincidere con il primo passaggio nella stessa implementazione.
Gli ID falliti restano falliti. Cache incompleta/quota richiede una politica
esplicita di rigenerazione deterministica per gli ID già generabili, senza
inventare disponibilità o saltare errori precedenti.

Nella campagna successiva alla proposta 1 il secondo passaggio di generazione
pesa 2.307 secondi cumulati, **13,00% del lavoro dei worker** (prima: 4.750 s,
21,25%). Questo è il massimo lavoro lordo eliminabile
da questa sola cache, prima di codifica/I/O/ricostruzione e senza convertirlo
automaticamente in minuti trascorsi. Non elimina il primo passaggio né
l'assemblaggio. Anche il formato numerico e il producer devono essere condivisi
con il percorso ordinario; l'orchestrazione delle due fasi resta dell'analisi.

### Priorità 3 — Validare la trasformazione locale

Il riuso VE-06 evita i controlli statici, ma ogni controfattuale attraversa
ancora `inputShape` sull'intero payload e `validateVotes` su tutte le schede e
preferenze. Introdurre un costruttore interno di delta certificato: dato un
input già validato e un intervento tipizzato, controllare le sole schede
modificate, i totali collegati, i budget, le combinazioni senza preferenze e
le viste TAA interessate. I sottoalberi immutabili invariati mantengono la prova.

Il confine pubblico rimane rigoroso; non è un'opzione `skipValidation` concessa
al chiamante. Il confronto con il validatore completo deve coprire tutte le
rappresentazioni e gli override. Il budget attuale delle perturbazioni è il
13,67% dopo la proposta 1; il guadagno effettivo è una frazione da misurare.

### Priorità 4 — Eseguire tutte le norme, materializzare solo quanto serve

`runPoliticsReformScrutiny` costruisce e clona il risultato composto completo,
incluse tutte le comunicazioni intermedie; nell'analisi viene subito proiettato
su seggi/affiliazioni, stato e diagnostica. Separare il motore legale da chi
raccoglie il risultato: percorso completo per scrutinio diretto/ispezione;
proiezione compatta per Monte Carlo, condivisa con l'ordinario dove sufficiente.

Si eseguono gli stessi stadi legali, fallback e sorteggi. Si conservano errori,
avvisi, esiti parziali e conteggi ignoti. Il percorso interno posseduto può
evitare il clone terminale; comunicazioni e stringhe puramente documentali
possono essere materializzate soltanto dal consumer completo. Non si presume
che il 52,00% dello scrutinio sia tutto costo di reporting: serve separarne i
tempi nel worker browser.

### Priorità 5 — Piano numerico compilato e kernel M02

Il campo contiene cicli su passi, comuni e componenti, factory RNG e array
temporanei. Compilare una volta gli indici numerici di geografia/componenti,
le maschere di supporto e gli indirizzi stabili; riusare workspace contigui per
singolo worker e generare blocchi di normali. Gli indirizzi devono dipendere
da seed, ID globale e identità del dominio, mai da worker o ordine di completamento.
Non cambiare numero/ampiezza dei passi, coefficienti, dipendenze o supporti nulli.

Dopo tale preparazione, confrontare TypeScript e un kernel Wasm mirato per
campo e conteggi, includendo il costo dei buffer. La
[memoria lineare Wasm](https://webassembly.org/getting-started/js-api/) consente
un'interfaccia numerica; non richiede un port dello scrutinio o della UI.
Un singolo batch per chiamata è una proposta da misurare, non una garanzia di
vantaggio. Verificare determinismo anche del kernel/numerical build, comprese
operazioni trascendenti e ordine delle somme sulle piattaforme supportate.

### Priorità 6 — Riutilizzo incrementale degli stadi legali

Valutare un piano di dipendenze esplicito, con stato base per singolo ID e delta
per alternativa. Candidature, metadati e parte delle graduatorie sono comuni;
variano figure, percentuali e comunicazioni dipendenti. Il denominatore delle
percentuali di preferenza è il totale valido del collegio: un voto aggiunto
può cambiarlo anche per candidati delle altre liste locali.

Soglie, premio congiunto, riparti, cap, plurielezioni e recuperi possono avere
effetti nazionali e fra Camere. Un cache hit su uno stadio casuale richiede
anche gestione esplicita dello stato RNG in ingresso/uscita, o una politica
versionata di sorteggi equivalente e documentata. Non basta osservare che il
vincitore locale non cambia. È un intervento architetturale ad alto costo,
successivo ai primi quattro, con verifiche di equivalenza al motore completo.

### Verifica e ordine di lavoro proposto

Prima strumentare nel browser generazione (campo/RNG/conteggi) e scrutinio
(controlli/calcolo/materializzazione), su pochi ID dello snapshot. Poi
proseguire separatamente con 2, 3 e 4 dopo la priorità 1 verificata, misurando anche allocazioni e RAM;
usare quelle misure per decidere 5 e 6. Nessuna nuova campagna lunga viene
avviata dall'agente.

Per un nuovo campionatore non si confrontano i vecchi numeri estratti:
verificare distribuzioni, momenti, code, zeri strutturali, correlazioni,
conservazione e ripetibilità a parità di nuova versione. Per la legge resta il
confronto sul medesimo input concreto, con tutte le interpretazioni approvate.
Versionare stream e implementazione numerica; la compatibilità fra versioni
è una decisione distinta dalla correttezza, come discusso anche nella
[politica RNG di NumPy](https://numpy.org/neps/nep-0019-rng-policy.html).
Il rilassamento non permette di mescolare vecchi e nuovi aggregati in una ripresa.

Fitting (~50 s), commit (~4 s), proiezioni e più worker non sono la priorità.
La RAM libera minima era circa 2,29 GiB e il precedente OOM con otto worker
resta un vincolo concreto. Ridurre prima memoria e lavoro per ID.
