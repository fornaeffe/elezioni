# Analisi dell'effetto del voto: piano di implementazione

Stato: VE-01 e VE-02 implementati il 29 dicembre 2026; VE-03 e VE-04 implementati e
verificati il 31 dicembre 2026. VE-05: baseline riforma/M02 eseguita da Luca e
revisionata il 1 gennaio 2027: 1.000 ID, quattro worker, h=1.000, circa 2h13m.
Evidenze e limiti nella [revisione della baseline](../history/2027/2027-01-01-vote-effect-baseline-review.md).
VE-06 implementato con profiling e replay mirati, stima centrale preliminare
di h e valutazione WebAssembly; confronto nazionale post-modifiche eseguito da
Luca e [revisionato il 2 gennaio](../history/2027/2027-01-02-vote-effect-performance-review.md):
circa 96 minuti contro 133, con gli stessi aggregati. Proposte ulteriori nelle
[decisioni VE-06](../politics-vote-effect-optimizations.md#proposte-successive).
Seguono VE-07 UI e VE-08 matrice finale. Il blocco locale
del runner è stato ricondotto ai permessi della cartella temporanea di Windows.
Verifiche e limiti nelle history di
[VE-01](../history/2026/2026-12-29-vote-effect-ve01.md) e
[VE-02](../history/2026/2026-12-29-vote-effect-ve02.md),
[VE-03](../history/2026/2026-12-31-politics-vote-effect-runtime.md) e
[VE-04](../history/2026/2026-12-31-politics-vote-effect-page.md).
Incorporate le decisioni di Luca sulla proposta iniziale e sull'avvio direttamente
da uno scenario valido. Pagina e motore sono disponibili; questo documento
distingue le funzionalità implementate dalle verifiche nazionali e dai passi
successivi di ottimizzazione e revisione UI.

## Obiettivo e perimetro

Da uno **scenario politico valido**, aprire una pagina dedicata che stimi
l'effetto dell'aggiunta di voti a ciascuna lista votabile nel territorio scelto.
La pagina permette di scegliere il numero di simulazioni dell'analisi; non
richiede un'esecuzione ordinaria precedente o un risultato con almeno 1.000
simulazioni. Generare ogni input base e confrontarne lo scrutinio con quello
perturbato nella **stessa** simulazione.

Lo scenario può provenire dall'editor corrente, da un file di scenario o,
facoltativamente, dallo scenario eseguito di un risultato salvato. Al lancio
congelare una copia autonoma validata, con il numero di simulazioni scelto per
l'analisi. Le successive modifiche del draft non cambiano l'analisi avviata;
aprire un risultato non sostituisce implicitamente il draft.

Supportare le quattro coppie del workspace comune: riforma 2026 e Rosatellum,
ciascuno con M01 e M02. Escludere regionali e comunali. Il perimetro degli eletti
resta quello domestico effettivamente simulato; nessun risultato Estero viene
inventato.

Il riferimento concettuale è [valore_voto](https://github.com/fornaeffe/valore_voto):
conservarne la valutazione degli effetti medi pesati dalle preferenze personali,
senza vincoli sul vecchio algoritmo o sulla vecchia UI. Le probabilità richieste
qui riguardano il blocco di voti aggiunto, non il singolo voto.

## Decisioni concordate

- Avvio da scenario valido, senza numero minimo di simulazioni già eseguite.
  Numero di simulazioni scelto nella pagina dell'analisi; 1.000 è il valore
  iniziale suggerito, non un requisito di accesso.
- Intervento predefinito su **entrambe le Camere**, se entrambe rinnovate.
- Aggiungere lo stesso numero intero $h$ di voti alla stessa lista **in ciascun
  ramo interessato**: $h$ alla Camera e $h$ al Senato, non $h/2$ per ramo.
- Interpretare l'intervento come conversione di elettori senza voto valido in
  voti alla lista senza preferenze. Elettorato e voti delle altre liste invariati.
- Preservare candidature, affiliazioni e preferenze già espresse. Aggiornare le
  grandezze che derivano legalmente dai nuovi voti.
- Conservare la normale politica dei sorteggi. La comparsa o scomparsa di un
  sorteggio può spostare gli esiti successivi del flusso sequenziale; non serve
  un accoppiamento per contesto fra originale e controfattuale.
- Calcolare soltanto $P(\delta>0)$, $P(\delta<0)$ ed $E[\delta]$ per destinatario,
  ramo e ambito. Non calcolare distribuzioni complete, probabilità di almeno un
  cambiamento nell'intero Parlamento o altre analisi degli eventi.
- Usare direttamente la formula di scala con $K=10$, senza campione pilota,
  ricerca di soglie, ottimizzazione dell'incremento o confronto automatico con
  altri valori di $h$.
- Un solo $h$ per tutte le liste e tutte le simulazioni confrontate. L'incremento
  appartiene a $\{10^k:k\in\mathbb Z_{\ge0}\}=\{1,10,100,1000,\ldots\}$,
  sia nella scelta automatica sia in quella manuale. Gli esponenti negativi
  sono esclusi perché l'incremento deve essere un numero intero di voti.
- Imporre un limite percentuale dei voti validi e rispettare l'elettorato
  disponibile; nessun clipping diverso per lista, ramo o simulazione.
- Quattro o cinque eventi su un solo destinatario sono risultati utilizzabili.
  $K$ non è una soglia di pubblicazione o di ammissibilità delle stime.
- Mostrare $E[\delta]/h$ come effetto medio per voto sull'intervallo analizzato.

## Geografia dell'intervento nelle due Camere

Non dedurre corrispondenze tra collegi da codici o nomi uguali. I confini delle
due Camere e le rappresentazioni fisiche/derivate possono differire.

Per la prima versione rappresentare la destinazione come selezione esplicita di
un collegio per ciascun ramo interessato. La pagina mostra entrambi i collegi
prima dell'avvio. Precompilare il secondo soltanto quando la geografia esatta
dello scenario certifica una corrispondenza univoca; altrimenti richiederne la
scelta fra le destinazioni geograficamente pertinenti. La selezione configura
l'analisi senza modificare lo scenario di provenienza o un risultato salvato.

L'esperimento è aggregato sui collegi dichiarati: non ricostruisce identità o
astensione congiunta dei singoli elettori, dati non presenti nel modello.
L'aggiunta di $h$ voti in ciascun ramo non certifica l'identità delle persone
convertite nelle due schede.

Permettere le modalità «Entrambe», «Camera», «Senato». In un rinnovo singolo è
disponibile soltanto il ramo rinnovato. Il selettore del ramo **da osservare nei
risultati** è distinto dalla modalità dell'intervento.

Le alternative confrontabili in modalità congiunta sono le liste con lo stesso
ID di scenario e candidatura effettiva nelle due destinazioni. Non associare
liste diverse per nome, componenti comuni o coalizione. Le altre liste restano
visibili con la ragione dell'indisponibilità e possono essere analizzate nella
modalità di un solo ramo. «Altre liste» rimane una categoria aggregata di
supporto, non una scelta di voto a una specifica lista presentata; può restare
nei destinatari dove previsto dai contratti esistenti.

Il selettore geografico usa i livelli legali della legge attiva. Nel Rosatellum,
un plurinominale comprende più schede uninominali: ripartire i suoi $h$ nuovi
voti fra le schede fisiche per elettorato, con arrotondamento deterministico a
resti maggiori e capacità limitata. In TAA aggiornare prima le schede fisiche e
poi la vista proporzionale. Ordinare i pareggi con ID stabili, senza consumare
il flusso casuale dello scrutinio. Documentare la ripartizione nel risultato.

Usare gli stessi pesi geografici per tutte le liste. Se una lista non è votabile
in una parte della destinazione, non redistribuirne silenziosamente i voti su
un territorio diverso: rendere esplicita l'indisponibilità per quell'intervento.
Eventuali ricostruzioni subcomunali mantengono le etichette di stima delle fonti
esatte dello scenario dell'analisi.

VE-01 proietta geografia e dotazioni già decodificate in un catalogo immutabile.
I collegi congiunti devono condividere almeno un comune; questa pertinenza non
certifica l'identità delle porzioni subcomunali. La precompilazione è ammessa
soltanto se ogni comune della destinazione conduce a un'unica destinazione
dell'altro ramo e questa è la stessa per tutto il collegio. Non usare neppure
`unitId` uguali come prova di un overlay congiunto, che `SourceGeography` non
dichiara. Nei casi ambigui la scelta resta esplicita.

## Incremento: formula diretta e limiti comuni

Usare $N$, numero di simulazioni **richieste per questa analisi** nella pagina
dedicata. Accettare un intero positivo entro i limiti di risorse del servizio;
proporre 1.000 inizialmente, senza imporre un minimo di 1.000. Mostrare sempre
numero richiesto, elaborato e confrontabile. Precisione e numero di eventi
dipendono da $N$; un valore piccolo non invalida automaticamente la stima.

Assegnare alla nuova analisi gli ID deterministici $1,\ldots,N$. Usare lo stesso
$N$ sia nella formula dell'incremento sia nei denominatori delle misure,
indipendentemente da interruzioni o fallimenti. Non sostituirlo con il numero di
coppie riuscite o di ID già elaborati. Gli eventuali conteggi di un risultato
ordinario da cui è stato copiato lo scenario non entrano nella formula.

Per ogni ramo interessato $c$, ricavare $\overline V_c$, media dei voti validi
fisici della destinazione nelle simulazioni dell'analisi con input generabile, e $S_c$,
dotazione legale di riferimento. Non dedurre $S_c$ dal numero di eletti osservati.
I collegi speciali o privi di dotazione autonoma usano il bacino legale indicato
dall'adattatore; non dividere per zero o inventare seggi locali.

Estendere la formula originaria alle due Camere con un quoziente comune:

$$
q=\frac{\sum_{c\in C}\overline V_c}{\sum_{c\in C}S_c},
\qquad x=q\frac{10}{N}.
$$

Con un solo ramo coincide con $\overline V_c/S_c\cdot10/N$.
Il quoziente delle due Camere serve solo a scegliere una scala comune: $h$
viene comunque aggiunto interamente in ciascun ramo.

Definire l'arrotondamento automatico:

$$
Q_\uparrow(x)=
\begin{cases}
1 & x\le1,\\
10^{\lceil\log_{10}x\rceil} & x>1.
\end{cases}
\qquad h_0=Q_\uparrow(x).
$$

Quindi 1 resta 1, 2 diventa 10, 10 resta 10, 11 diventa 100, 100 resta 100
e 101 diventa 1000. Implementare la scelta mediante confronti con potenze
intere di 10, evitando errori di frontiera dovuti al logaritmo in virgola
mobile. La formula è una euristica di scala: non promette dieci eventi,
né risultati monotoni in $h$.

Prevedere una politica versionata del limite percentuale; valore iniziale
proposto $\alpha=1\%$, visibile nella pagina e nella provenienza dell'analisi.
Per ogni simulazione generabile e ramo interessato, il limite è il minimo
fra $\lfloor\alpha V_{s,c}\rfloor$ e la capacità residua fisica $E_{s,c}-V_{s,c}$.
Contare tutte le schede valide appropriate alla rappresentazione legale, compresi
i voti solo al candidato/soggetto; non contare due volte viste sovrapposte.

Ricavare un unico limite $H$ per tutta l'analisi, rispettando anche capacità e
candidature delle sottoschede. Usare il maggiore valore in
$\{1,10,100,1000,\ldots\}$ che non superi $\min(h_0,H)$. Per esempio,
con $h_0=100$ e $H=80$ usare $h=10$. Esporre sia $h_0$ sia $h$
effettivo e la ragione della riduzione. Se non è ammissibile nemmeno 1, non
avviare l'intervento e indicarne il vincolo. Nessuna riduzione separata nelle
singole simulazioni; un input non generabile produce copertura ignota.

Il controllo manuale permette di scegliere una potenza di 10 dello stesso
insieme, validata rispetto ai limiti comuni; non accetta altri interi come
20 o 200. Cambiare $h$ definisce una nuova analisi, non aggiorna i risultati
già calcolati.

Eseguire un passaggio di pianificazione sugli input delle $N$ simulazioni
dell'analisi, raccogliendo soltanto voti validi, elettorato, capacità e membership
diagnostica. Il passaggio genera gli input, senza eseguirne lo scrutinio o
valutare cambi di eletti. Riutilizzarne le statistiche compatte soltanto se già
presenti nella cache della medesima esecuzione dell'analisi, con identici
scenario, $N$, seed e implementazione. Non richiedere tabelle di un risultato
ordinario e non assumere che statistiche di un altro campione siano equivalenti.

Non conservare gli input completi di tutte le simulazioni per evitare un secondo
passaggio. Dopo la pianificazione rigenerarli deterministicamente durante il
calcolo delle coppie base/controfattuali. Un fallimento di generazione già
registrato conserva il proprio ID e non viene rilanciato in cerca di un esito
diverso. La pianificazione usa dati e vincoli, mai il numero o il segno dei
cambi di eletti; non è una calibrazione sugli esiti o un campione pilota.

## Scenario dell'analisi, provenienza e riuso della preparazione

Creare una sessione autonoma dell'analisi con ID, proprietario, copia dello
scenario eseguito, $N$, seed, provenienza effettiva, configurazione dell'intervento
e membership dei propri ID. Nella copia eseguita impostare
`execution.simulations` al valore scelto nella pagina e validare il contratto
completo prima di avviare i worker. Non modificare la corrispondente proprietà
nel draft o nello scenario di un archivio sorgente. I seed dello scenario sono
espliciti nella configurazione; mantenerli invariati finché l'utente non li
modifica con un controllo esplicito, senza randomizzazione all'avvio.

Il **contratto** è unico per questa esecuzione: scenario eseguito, legge, modello,
versioni, dipendenze esatte, stato numerico, seed e convenzioni di generazione.
L'**input concreto** dello scrutinio varia per ID: voti, preferenze, candidature
generate e relativa identità della simulazione. Un'impronta di questo payload
sarebbe quindi diversa per simulazione, pur avendo tutte lo stesso contratto.

La prima versione non richiede tali impronte individuali e non aggiunge una
nuova tabella di evidenze ai risultati ordinari. Riutilizzare i contratti di
provenienza di `scenario/envelopes.ts`, i tre stage key e la preparazione comune
per costruire la provenienza della nuova analisi. L'origine facoltativa da
draft, file o risultato è informazione di provenienza, non una dipendenza di
calcolo o un requisito per conservare e riaprire l'analisi.

Una sola impronta della concatenazione degli input potrebbe verificare l'intera
serie soltanto dopo averla rigenerata tutta; non sarebbe una verifica puntuale
dell'input di un singolo ID. Non è necessaria per questo piano.

Uno scenario sintatticamente valido deve anche superare la validazione della
coppia legge/modello, delle candidature e delle dipendenze esatte caricate.
L'assenza di asset richiesti è un errore di preparazione, non un motivo per
scaricare automaticamente versioni più recenti o richiedere un risultato già
eseguito. Registrare l'identità dell'implementazione realmente usata.

Per M02 eseguire normalmente il fitting quando non esiste preparazione
riutilizzabile. Riusare cache o checkpoint compatibili come ottimizzazione,
mostrando riuso, preparazione e avanzamento. Verificare sempre dipendenze,
versioni, seed di fitting, basi e identità dei componenti numerici.

Un cambio del solo $N$ non cambia il modello da adattare. Usare il riuso per
stage del servizio comune senza rifitting se gli input consumati coincidono.
Il checkpoint portabile resta però vincolato all'intero scenario: quando quello
sorgente ha un $N$ diverso, validarlo prima nel proprio scenario di origine e
ammetterne gli stati soltanto attraverso i controlli di riuso per stage della
nuova preparazione. Non sovrascrivere l'impronta del checkpoint o allentare la
validazione dei file per farli coincidere con il nuovo scenario. Se il riuso
non è possibile, preparare da zero e registrarlo; non bloccare una nuova analisi
valida soltanto perché manca un checkpoint.

Non è necessario riprodurre o confrontare un vecchio risultato ordinario:
lo scrutinio base viene calcolato nella stessa analisi dei controfattuali.
Copiare lo scenario di un archivio avvia una **nuova analisi** con il proprio
$N$ e la propria provenienza, non un replay promesso degli esiti storici.
Un archivio visualizzabile può contenere uno scenario non più eseguibile; le
verifiche di modello e dipendenze restano obbligatorie.

La rigenerazione deterministica è necessaria per pianificazione e ripresa della
medesima analisi. In questi casi scenario, $N$, seed, asset, stato numerico e
implementazione devono coincidere. Conservare il controllo dell'identità del
compute packet; un aggiornamento incompatibile richiede una nuova analisi,
senza mescolare aggregati prodotti da implementazioni diverse. Verificare nei
test ripetibilità e parità con il percorso ordinario sulle stesse fixture;
non imporre confronti con un risultato preesistente come prerequisito runtime.

## Perturbazione e confine dello scrutinio

Usare `execution/compute-inputs.ts` per generare una simulazione e ottenere
`PoliticsSimulationRequest`. Lo scrutinio resta quello selezionato nel registro
di `simulation-scrutiny.ts`.

Per ogni ID $1,\ldots,N$ dell'analisi:

1. Generare e validare l'input base con lo stato numerico condiviso, riproducendo
   quello della pianificazione.
2. Eseguire una volta lo scrutinio base con i suoi flussi normali.
3. Per ogni lista votabile, costruire una copia indipendente con $h$ voti in
   ciascun ramo selezionato.
4. Validare la copia e rieseguire tutto lo scrutinio del rinnovo.
5. Estrarre gli eletti finali, accumulare le tre misure e rilasciare la copia.

Non passare al controfattuale il seed di un'altra simulazione, non riusare un
contesto RNG già consumato, non generare nuovi candidati e non rilanciare
`assembleReformSimulation` sui conteggi perturbati: rigenererebbe le preferenze.
Usare gli stessi seed e ID della coppia con contesti nuovi per ogni scrutinio; gli eventuali
spostamenti dei sorteggi sequenziali sono ammessi.

Implementare adattatori di perturbazione per legge, registrati tramite ID
stabile. Devono preservare i payload supplied e generated e rispettare entrambe
le rappresentazioni dei voti, attributed e components. Aggiungere voti diretti
alla lista, aggiornare i candidati collegati e i totali fisici; mantenere
invariati i voti solo al candidato/soggetto. Ricalcolare nel normale scrutinio
le attribuzioni che dipendono dai nuovi rapporti di voto.

Per le preferenze con certificato di combinazioni, incrementare le schede senza
preferenze senza modificare alcun conteggio di candidato. Per preferenze
adjudicated o missing rispettare la loro rappresentazione; non inventare
preferenze o certificati. La provenienza dell'analisi descrive l'intervento
senza sovrascrivere lo scenario di provenienza o un archivio ordinario.

Estrarre i calcoli condivisi di totali collegati e viste TAA in helper di dominio
usati anche dall'assemblaggio, soltanto dove eliminano una reale duplicazione.
I test devono dimostrare che l'estrazione non modifica gli input ordinari.
Non cambiare la legge, i fallback o la politica casuale dello scrutinio.

## Conteggi, misure e copertura

Sia $Y^G_{s,b}$ il numero finale di eletti del destinatario $b$ nell'ambito $G$
e $Y^{G,+a}_{s,b}$ il corrispondente controfattuale con voti alla lista $a$:

$$\delta^G_{s,a,b}=Y^{G,+a}_{s,b}-Y^G_{s,b}.$$

Usare ambiti locali distinti per i due collegi e ambiti nazionali per Camera,
Senato e totale dei rami rinnovati. Per il totale sommare prima i conteggi della
stessa simulazione, poi valutarne segno e media. Non sommare probabilità dei rami:
un guadagno alla Camera e una perdita al Senato possono compensarsi.

Contare gli eletti effettivi dopo plurielezioni e recuperi, alle destinazioni
finali; non gli entitlement iniziali. Riutilizzare `finalAffiliations` e i
contratti di presentazione. Seggi di premio privi di collegio possono avere
effetti nazionali senza appartenere alla vista locale.

Nel Rosatellum mantenere unità disgiunte: proporzionali di lista; uninominali di
lista autonoma nella stessa lista; uninominali di coalizione come unità del
soggetto sostenitore quando non attribuibili individualmente. Non distribuire
questi ultimi fra le liste per quote di voto. Le unità senza affiliazione restano
esplicite. Per le loro preferenze personali riusare il contratto disgiunto del
compositore; nessuna duplicazione del medesimo seggio nei punteggi.

Per ogni alternativa/destinatario/ambito mantenere conteggio positivo,
conteggio negativo, somma delle differenze e copertura. Gli zeri sono inferibili
dal numero di coppie note. Non salvare istogrammi o tutti i delta individuali
quando gli aggregati sono sufficienti.

Con copertura completa le misure sono:

$$
\widehat P(\delta>0)=n_+/N,\qquad
\widehat P(\delta<0)=n_-/N,\qquad
\widehat E[\delta]=\sum_s\delta_s/N.
$$

Con esiti ignoti mantenere $N$, il denominatore richiesto per l'analisi. Per ciascun
evento usare i limiti $[n_{\pm}/N,(n_{\pm}+u)/N]$. Per la media usare limiti
sulle differenze ricavati da conteggi confermati, dotazioni legali e possibili
esiti mancanti; non presentare una somma parziale divisa per $N$ come media
esatta. Zero mancante, fallimento e intervento non calcolabile sono distinti.

Conservare gli ID assegnati all'analisi per fallimenti, esiti parziali, input mancanti e
diagnostica controfattuale. Non rigenerare ID sostitutivi o filtrare soltanto le
coppie riuscite. Le coperture di destinatari/ambiti diversi possono differire;
un conteggio è noto soltanto se certificato dal relativo contratto.

Mostrare sempre conteggi ed esiti osservati. Quattro o cinque eventi, anche su
un solo destinatario, non causano avvisi di inutilizzabilità o esclusioni.
Con zero eventi usare «Nessun cambiamento osservato in … simulazioni», senza
dedurre probabilità nulla. Riservare «eventi insufficienti» a eventuali
inferenze aggiuntive effettivamente non sostenibili, non alle tre misure base.
Gli intervalli binomiali economici possono accompagnare le probabilità come
precisione Monte Carlo, separatamente dai limiti dovuti ai dati mancanti; non
aggiungere bootstrap o altre campagne automatiche.

## Effetto medio per voto e voto più efficace

Mostrare $\widehat E[\delta]/h$ come effetto medio per voto della perturbazione
finita. Non dividere le probabilità per $h$ per dedurre la probabilità di un
singolo voto decisivo.

Con valutazioni personali $u_b\in\{-2,-1,0,1,2\}$ sulle unità disgiunte:

$$
\operatorname{score}(a)=\frac{10^6}{h}
\sum_b u_b\,\widehat E[\delta^{\mathrm{nazionale}}_{a,b}].
$$

Usare di default il totale nazionale dei rami rinnovati, compresi effetti nel
ramo non perturbato. $h$ misura la dimensione dell'intervento, anche quando
aggiunge $h$ schede in ciascuno di due rami; non introdurre un fattore due
implicito. Esplicitare l'unità «effetto medio di un voto alla lista in ciascun
ramo selezionato» e le due componenti Camera/Senato.

Valutazioni neutrali iniziali e nessuna preferenza dedotta da colore, nome o
coalizione. Quando le medie sono intervalli, propagare correttamente i pesi
negativi; non proclamare una graduatoria certa da medie incomplete o da poche
osservazioni. Non stimare probabilità di primo posto. La modifica delle
preferenze usa soltanto la matrice delle medie e non avvia nuovi scrutini.

## Moduli, worker, memoria e persistenza

Percorsi proposti, da creare durante l'implementazione:

| Responsabilità | Percorso sotto `web/src/lib/` |
| --- | --- |
| Tipi, identità dell'analisi e capability per legge | `politics/vote-effect/types.ts`, `registry.ts` |
| Snapshot autonomo e identità della richiesta | `politics/vote-effect/snapshot.ts` |
| Geografia e destinazioni dell'intervento | `politics/vote-effect/geography.ts` |
| Formula, arrotondamenti e vincoli comuni | `politics/vote-effect/planning.ts` |
| Perturbazioni legali | `politics/vote-effect/reform.ts`, `rosatellum.ts` |
| Producer dei conteggi fisici e confine delle perturbazioni | `politics/vote-effect/perturbation.ts`, `adapter.ts` |
| Conteggi finali, copertura e tre misure | `politics/vote-effect/aggregation.ts` |
| Presentazione, scala per voto e punteggio | `politics/vote-effect/presentation.ts` |
| Preparazione esatta e analisi di un ID | `politics/vote-effect/execution.ts` |
| Cache derivata, commit e ripresa | `politics/vote-effect/storage.ts` |
| Protocollo tipizzato e client | `politics/vote-effect/protocol.ts`, `client.ts` |
| Coordinamento e compute in background | `workers/vote-effect.worker.ts`, `vote-effect-compute.worker.ts` |
| Composizione della pagina | `politics/vote-effect/VoteEffectPage.svelte` |

Usare un servizio di esecuzione dedicato che accetta scenario e configurazione
dell'analisi. Il lettore dei risultati può fornire facoltativamente uno scenario
o un checkpoint, senza diventare proprietario del fitting o degli scrutini e
senza essere richiesto nel percorso da solo scenario. Riutilizzare confini e
primitive dell'esecuzione comune per compute
packet, checkpoint, allocazione dei worker e commit ordinato. Estendere il
trasporto con richieste tipizzate, senza duplicare il pool o usare cast per
adattare protocolli incompatibili.

Un task di calcolo elabora un ID e le sue alternative in sequenza: input base e
un solo controfattuale residenti. Non creare un worker per lista e non chiamare
`computePoliticsRun` per ogni alternativa, che ripeterebbe generazione e
presentazione completa. Trasferire incrementi aggregati compatti e diagnostica
per blocchi, non interi risultati controfattuali o tabelle UI.

Memoria degli aggregati O(alternative × destinatari × ambiti), indipendente dal
numero di simulazioni; membership e diagnostica crescono con gli ID e sono
lette/scritte a blocchi. Aggiornamenti UI limitati e cooperazione fra alternative
per annullamento. Non presentare l'interruzione di uno scrutinio sincrono come
istantanea.

Persistenza dell'analisi separata dai risultati ordinari, con sessione autonoma
protetta da proprietario/ID. Salvare la copia dello scenario e la provenienza
comune una volta, poi cache e progressi derivati. La chiave comprende scenario
eseguito, $N$, seed, provenienza di esecuzione e stato numerico, geografia,
destinazioni, rami perturbati, lista delle alternative, $h$ e versioni delle
politiche. Non richiedere l'ID o la copertura di un risultato sorgente.
L'eliminazione di un risultato da cui era stato copiato lo scenario non deve
eliminare l'analisi o uno stato numerico che essa ancora possiede: riusare i
contratti di proprietà/condivisione immutabile senza riferimenti pendenti.

Cambiare $N$ crea una nuova configurazione: ricalcolare scala e limiti perché
$h_0$ dipende da $N$ e non sommare automaticamente nuovi campioni agli aggregati
esistenti. Il fitting compatibile resta riutilizzabile. Le preferenze personali
non invalidano il calcolo. Una ripresa mantiene invece il medesimo $N$ richiesto,
anche quando solo una parte degli ID è già elaborata.

Salvare in modo atomico aggregati, ID elaborati e diagnostica al confine di una
simulazione; riprendere senza doppio conteggio. Dopo annullamento conservare
soltanto commit completi e rendere esplicita la copertura residua. Su quota
insufficiente mantenere il checkpoint già confermato e offrire recupero o uso
temporaneo; mai pubblicare una cache come completa senza tutti i commit.

Nessun nuovo payload massivo negli archivi ordinari. Un eventuale export
strutturato dell'analisi deve includere scenario eseguito, $N$, configurazione,
provenienza effettiva, risultato worker e copertura, senza richiedere un risultato
ordinario sorgente. L'origine facoltativa resta metadata. Mantenere le utility
generiche in `core/result-export.ts`; CSV tabellare. Non esportare come dati
presenti gli input originali che si possono soltanto rigenerare.

## Pagina dedicata

Creare `web/src/routes/politics/vote-effect/+page.svelte`, apribile direttamente
senza ID di risultato. Consentire di usare lo scenario corrente con un'azione
esplicita o importare un file di scenario; offrire inoltre un collegamento dai
risultati per copiarne lo scenario eseguito, anche con meno di 1.000 simulazioni.
Riutilizzare validazione e routing comuni, senza un nuovo editor JSON o una
seconda implementazione del validatore.

Query string e IDB permettono di riaprire una sessione dell'analisi già salvata.
La route statica deve funzionare con caricamento diretto, refresh, navigazione
e base `/elezioni`. Un link con ID locale non trasferisce la sessione a un altro
browser: quando manca, offrire import o nuova analisi da scenario senza
sostituire silenziosamente la sessione richiesta.

La pagina espone scenario scelto, **numero di simulazioni dell'analisi** (1.000
inizialmente), seed espliciti, rami dell'intervento, collegi, valore
automatico/manuale di $h$, limiti applicati e avvio esplicito. Il numero di
simulazioni del draft o del risultato eventualmente selezionato non vincola
quello dell'analisi. Mostrare gli errori di validazione presso i controlli;
indicare come cambiare $N$ influenza lavoro atteso e incremento automatico.
L'apertura non avvia automaticamente fitting, generazione o scrutini. Mostrare le fasi
preparazione, pianificazione, analisi, completamento/interruzione con conteggi e
tempi. La stima del lavoro si basa su misure osservate, non su una promessa di
durata ricavata da $K$.

Risultati: selettore della lista votata, vista locale/nazionale, ramo osservato
e tabella/grafico accessibile con le tre misure e copertura; valutazioni delle
unità e voto più efficace nazionale. Distinguere graficamente probabilità di
guadagno/perdita da seggi medi. Il cambio di vista o delle preferenze non causa
nuovi scrutini; il cambio dell'intervento richiede una nuova analisi esplicita.

Seguire Svelte 5: stato locale in `$state`, calcoli e richieste dipendenti in
`$derived`/async derived dove appropriato, eventi espliciti per il lavoro; niente
mutazioni di stato in `$effect`. Controlli nativi, CSS con un solo proprietario,
token globali esistenti. Errori localizzati al confine UI tramite il contratto
`operation-error.ts`, codici e diagnostica espandibili, stato annunciato senza
spostare il focus. Ignorare risposte di job o risultati superati; alla navigazione
terminare anche i compute worker figli.

## Sequenza di implementazione e verifiche

### VE-01 — Contratti, geografia e pianificazione

- [x] Tipi e registry per entrambe le leggi; snapshot autonomo dello scenario,
  $N$ configurabile senza soglia di ingresso e identità dell'analisi.
- [x] Selezione Camera/Senato e collegi fisici/derivati senza equivalenze implicite.
- [x] Formula diretta con $K=10$, arrotondamento alle potenze di 10, selezione
  manuale nello stesso insieme e limiti globali.
- [x] Test mirati per rinnovo singolo/congiunto, filings, speciali, nessuna
  dotazione autonoma, arrotondamenti, capacità e $N$ piccolo/invalido/modificato.
  Nessun campo nuovo negli archivi ordinari.
- [x] Casi di frontiera della scala: valori sotto 1, potenze esatte, valori appena
  superiori a una potenza, cap fra due potenze, cap sotto 1 e rifiuto di incrementi
  manuali che non siano potenze di 10.

Il planner consuma osservazioni compatte di schede fisiche già validate, non
legge richieste worker o conteggi grezzi. VE-02 implementa il producer puro dei
conteggi dall'input legale, compresi gli override supplied; la sequenza dei job
e degli ID appartiene a VE-03. Il planner usa un
byte per ID per mantenere la membership e accetta una sola osservazione per ID;
richiede il passaggio completo prima di fissare $h$. Quoziente e limite
percentuale usano aritmetica intera esatta. La ripartizione geografica è una
funzione pura a resti maggiori con saturazione preventiva delle capacità e
pareggio per ID fisico; non modifica gli input e non esegue sorteggi.

Il limite numerico di $N$ riusa `execution/simulation-limits.ts` anche nel
percorso ordinario: è il budget esistente della membership, non una nuova soglia
minima o una garanzia prestazionale. Checksum dei byte degli asset, binding dei
compute packet e preparazione numerica restano compiti della fase VE-03.

### VE-02 — Perturbazione legale e misure pure

- [x] Adattatori riforma/Rosatellum, preferenze e totali collegati coerenti.
- [x] Helper condivisi con l'assemblaggio soltanto dove necessari.
- [x] Aggregazione locale/nazionale dei tre indicatori, media per voto e score.
- [x] Fixture legali ridotte: $h=0$ interno come identità; differenze positive e
  negative, spostamenti di più seggi, compensazione fra Camere, effetti del premio,
  TAA, recuperi, plurielezioni, voti supplied/components/attributed, preferenze.
- [x] Verificare che l'input originale non sia mutato, che ogni alternativa
  riparta dalla base e che l'estrazione di helper preservi l'esecuzione ordinaria.
- [x] Verificare gli stream normali senza richiedere sorteggi accoppiati.
- [x] Coperture incomplete, limiti della media, punteggi con pesi negativi,
  neutralità, unità disgiunte e casi con soli quattro/cinque eventi.

Il registry associa ogni legge al suo adattatore puro. `voteEffectBallotCounts`
legge i conteggi dall'input effettivo, non dai risultati aggregati; per il
Rosatellum richiede separatamente gli elettorati fisici esatti della generazione,
assenti dall'input di scrutinio. I totali dei candidati includono già i voti al
solo candidato; le sole ulteriori schede disgiunte sono quelle di Altre liste.
`perturbVoteEffectInput` riceve l'incremento comune già pianificato e restituisce
un input indipendente. Non ricalcola fitting, candidature, preferenze o sorteggi;
gli scrutini vengono chiamati dal futuro driver VE-03 con i contesti normali.

Per la riforma, l'input perturbato passa il validatore legale esistente. Nuove
schede senza preferenze estendono soltanto la combinazione vuota del certificato,
oppure la aggiungono; adjudicated e missing mantengono la loro rappresentazione.
Gli incrementi delle schede speciali aggiornano anche il candidato collegato,
la vista TAA e il budget delle sue preferenze. Un override supplied della vista
compatibile conserva gli scostamenti preesistenti: si aggiunge il delta fisico,
senza riscrivere gli altri conteggi. Le componenti di voto al solo soggetto o
candidato restano fisse e vengono riattribuite dal normale scrutinio.

La proiezione distingue eletti confermati, seggi legalmente vacanti e identità
irrisolte. Usa affiliazioni e indirizzi finali della riforma, compresi recuperi
di seggi di premio. Il locale riforma segue `electedAt.collegeId`, come le serie
esistenti; il locale Rosatellum include gli uninominali delle schede fisiche del
plurinominale scelto e gli eletti proporzionali nello stesso plurinominale.
I seggi senza collegio finale sono soltanto nazionali. Gli uninominali di
coalizione Rosatellum restano l'unità disgiunta del soggetto sostenitore; quelli
autonomi appartengono alla rispettiva lista. Il conteggio personale Rosatellum
usa `candidati_*.ELETTO`, non quote `liste_pluri.ELETTI` o flag di elezione altrove.

Il layout delle misure vincola unità, ambiti e dotazioni legali alla richiesta;
il totale nazionale somma i rami nello stesso ID prima di calcolare il segno.
L'accumulatore riceve un lotto completo per ID con tutte le alternative, valida
prima di committare e impedisce duplicati. Conserva soltanto colonne aggregate
e un byte di membership per ID; non gli istogrammi o i singoli delta storici.
Gli ID ancora non elaborati restano ignoti nel denominatore richiesto. Le medie
sono intervalli quando necessario; guadagni/perdite confermati possono restare
noti anche con media incerta. Lo score propaga i pesi negativi e conserva tutte
le alternative, senza ordinare intervalli sovrapposti come una graduatoria certa.

Helper condivisi: `reform-2026/ballot-counts.ts` per schede/vista TAA, usato
anche dall'assemblaggio; `ballot-identity.ts` per le candidature locali
Rosatellum, usato anche dalla presentazione; `seat-units.ts` per le unità
politiche disgiunte, usato anche dal compositore di maggioranze. Le verifiche
dei consumatori ordinari sono nella history di VE-02. Persistenza, protocolli,
gestione operativa di errori/annullamento e pagina restano nelle fasi successive.

### VE-03 — Preparazione autonoma, worker e ripresa

- [x] Avvio da scenario senza risultato o checkpoint; fitting ordinario e riuso
  per stage verificato, compreso cambio del solo $N$ senza modificare le regole
  di binding dei checkpoint portabili.
- [x] Compute packet e pool con budget aggiornato per base più controfattuale.
- [x] Pianificazione sulle $N$ simulazioni proprie e rigenerazione deterministica
  degli input per il calcolo base/controfattuali.
- [x] Cache derivata atomica, annullamento, ripresa, cancellazione e quote.
- [x] Test compatti per le quattro coppie; ripetibilità con uno/più worker,
  parità del base con l'esecuzione ordinaria sulle stesse fixture, riavvio senza
  doppio conteggio, checkpoint mancante o incompatibile, errori legali base e
  controfattuali, risposte superate e denominatore $N$ dopo interruzione.
- [x] Verificare autonomia dopo modifica del draft o rimozione dell'eventuale
  risultato sorgente, e invalidazione di pianificazione/aggregati al cambio di $N$.

Il [contratto operativo](../politics-vote-effect-runtime.md) descrive client,
cache e ripresa. Sono disponibili test mirati per le quattro coppie e prove
browser reali, anche sotto `/elezioni`. Il runner termina con codice 0, senza
errori, usando una cartella temporanea con ACL ereditabili normali. L'attesa
precedentemente osservata dipende dalla DACL nulla di `%TEMP%` su questa macchina;
dopo il reset comunicato dall'utente, le verifiche passano anche con `TEMP`/`TMP`
standard, senza override dei percorsi temporanei né timeout abbreviati.
Evidenze nella [diagnosi del runner](../history/2026/2026-12-31-playwright-windows-temp-acl.md)
e nella [history VE-03](../history/2026/2026-12-31-politics-vote-effect-runtime.md).

### VE-04 — Pagina da scenario e accessi facoltativi dai risultati

- [x] Route statica dedicata utilizzabile senza risultati, import/handoff dello
  scenario, collegamento facoltativo dai risultati e recupero dopo refresh.
- [x] Numero di simulazioni indipendente dal draft e senza minimo di 1.000,
  selezione congiunta predefinita, controlli dell'incremento e avanzamento.
- [x] Tre misure, copertura, effetto medio per voto e punteggio nazionale.
- [x] Export CSV tabellare attraverso le utility comuni. Archivi portabili
  strutturati dell'analisi non inclusi nella prima consegna.
- [x] Svelte MCP e verifica mirata dei componenti; fixture browser sintetiche
  per avvio da solo scenario, $N$ configurabile, selettori, tastiera, mobile,
  messaggi, annullamento, refresh e base path.
- [x] Verifica che il solo ingresso in pagina non avvii fitting o scrutini e che
  cambiare preferenze/vista non avvii richieste di calcolo.

La route `/politics/vote-effect/` importa un file di scenario o una copia del
draft; i collegamenti dall'editor e dai risultati trasferiscono una copia
indipendente dello scenario. Le analisi e le preferenze sono recuperabili nel
medesimo browser. Il [contratto operativo](../politics-vote-effect-runtime.md)
descrive ingressi, persistenza e comandi di verifica.

### VE-05 — Una baseline nazionale misurata: riforma + M02

Luca riferisce una prima analisi completa e utilizzabile sul laptop: scenario
default, rinnovo congiunto, 1.000 simulazioni e 4 worker, Emilia-Romagna P01 alla
Camera e corrispondente P01 al Senato, $h$ automatico pari a 1.000. Durata
indicativa di circa cinque ore; con 8 worker il browser si è bloccato per memoria
insufficiente. Sono osservazioni dell'utente, ancora prive delle nuove ricevute
strumentate: non sono un benchmark verificato né una diagnosi della causa dei
costi. Non ripetere la prova a 8 worker in questa fase.

- [x] Predisporre **una sola** campagna completa riforma/M02, default congelato,
  1.000 ID, 4 worker, entrambi i rami e i due P01 indicati; $h$ automatico,
  ricalcolato dal planner, senza imporre il valore osservato 1.000.
- [x] Comando `npm run benchmark:vote-effect`, distinto dai gate ordinari e senza
  avvio automatico di ulteriori coppie o di un'esecuzione ordinaria aggiuntiva.
- [x] Misurare preparazione, pianificazione e analisi; generazione pura,
  assemblaggio legale, proiezione, scrutinio base, perturbazione e scrutinio per
  lista; inizializzazione del pool, aggregazione, sigilli e commit. Distinguere
  durate complessive del pool e somme delle durate di lavoro dei worker.
- [x] Campionare memoria privata/working set dei processi Chrome isolati, CPU
  per processo e RAM libera di Windows; annotare limiti del campionamento.
  Registrare worker effettivi per fase, uso stimato dell'origine e payload
  logico per store, copertura e conteggi di eventi con $K=10$.
- [x] Salvare summary, ricevuta completa, timeline ed evidenze per ID/lista,
  scenario, risultato, CSV, log, report Playwright e profilo Chrome separato e
  persistente. Nuova directory per ogni invocazione; nessun retry automatico.
- [x] Predisporre uno smoke sintetico di soli due ID con lo stesso percorso
  statico, per verificare il runner senza avviare la baseline nazionale.
- [x] Sincronizzare l'import con il completamento dell'indice iniziale e salvare
  gli errori anche prima del calcolo; prove mirate con IndexedDB rallentato,
  errori di storage/import e asset mancanti. Preflight sullo scenario nazionale
  e sui P01 reali, senza fitting o simulazioni.
- [x] Luca lancia la baseline e comunica il percorso di `campaign.summary.json`.
- [x] Leggere prima la summary, poi fasi, distribuzioni, diagnostica e ID
  selezionati; identificare costi dominanti e crescita della memoria. I tempi
  dello scrutinio base della stessa analisi forniscono il confronto iniziale
  con il percorso ordinario, senza un'altra campagna da 1.000 ID.

Budget operativo iniziale: 12 ore, configurabile. Serve a consentire la misura
della durata osservata, **non** è un obiettivo di prestazione o una modifica al
limite dell'esecuzione ordinaria. La baseline resta ininterrotta: latenze di
annullamento/ripresa e profili CPU a livello di funzione sono esplicitamente non
misurati, da approfondire nella ricerca successiva. Le prove funzionali già
esistenti continuano a verificare annullamento e ripresa. Comandi e file nella
[guida della campagna](../politics-vote-effect-campaign.md).

### VE-06 — Ricerca e implementazione delle ottimizzazioni

Implementazione e verifiche mirate completate; [decisioni, limiti e comandi](../politics-vote-effect-optimizations.md).
Su scelta di Luca, la UI offre una stima centrale prima dell'avvio; la
pianificazione esatta resta necessaria per h definitivo e capacità comuni.
Il primo confronto nazionale di tempo/RAM è completato; le ulteriori campagne
restano affidate a Luca, senza aumentare i worker.

- [x] Partire dalle misure VE-05 e formulare ipotesi ordinate per impatto e costo.
  Il lavoro cumulato dei worker è concentrato in scrutinio/validazione (51,5%),
  generazione voti (30,4%), perturbazione/validazione (12,9%) e assemblaggio
  (4,9%). La lettura del codice conferma validazioni e copie complete ripetute;
  il profiling mirato e i limiti di attribuzione sono registrati nella history VE-06.
- [x] Usare profili CPU e memoria su campioni mirati, includendo allocazioni, GC,
  trasferimenti, copie, hash e attese di IndexedDB.
  Priorità iniziale: separare controlli, copie e stadi legali, poi profilare M02.
  Riprodurre gli stessi ID, scenario e h della baseline: un N diagnostico ridotto
  non deve cambiare silenziosamente h o lo snapshot usato per il confronto.
- [x] Cercare ottimizzazioni specifiche dell'analisi: lavoro duplicato fra
  pianificazione e analisi, input invarianti condivisibili, costo delle
  perturbazioni, riuso sicuro fra base e controfattuali, proiezioni, commit e
  osservabilità. Valutare il budget del pool sulla memoria effettivamente
  osservata, senza assumere che più worker riducano il tempo totale.
  Studiare proprietà e riuso dell'input validato fra base/controfattuali del
  medesimo ID, conservando il confine pubblico rigoroso e l'isolamento delle
  mutazioni. Il costo dei commit misurato è secondario: non partire da una
  riscrittura dello storage. I tre casi senza eventi osservati non autorizzano
  a saltare liste o simulazioni.
- [x] Cercare ottimizzazioni nella generazione dei voti: fitting/profili,
  generazione e aggregazione municipale, strutture numeriche, assemblaggio e
  materializzazione degli input. Conservare distribuzione, dipendenze, seed e
  proprietà statistiche; eventuali cambiamenti di metodo richiedono una decisione
  esplicita, non una scorciatoia prestazionale.
  La pianificazione ricostruisce anche l'input legale, benché legga soltanto
  conteggi fisici: valutare un percorso dedicato con disponibilità, override,
  conteggi speciali e limiti equivalenti. Un eventuale riuso fra i due passaggi
  richiede un budget esplicito, non una cache in RAM di 1.000 input completi.
- [x] Cercare ottimizzazioni nello scrutinio: profili dei passaggi legali,
  scansioni ripetute, indici, allocazioni e strutture dati; mantenere output,
  sorteggi ordinari, diagnostica e comportamento legale sugli stessi input.
- [x] Implementare interventi motivati dalle evidenze e verificarli su fixture
  e replay selezionati; Luca lancia gli eventuali confronti lunghi concordati.
  Documentare guadagno, costo della strumentazione e compromessi. Non estrarre
  nuovi ID per sostituire fallimenti, né rilanciare fallimenti legali approvati.

### VE-06B — Seconda ondata di performance proposta il 2 gennaio

- [ ] Seguire le [priorità motivate dalla nuova campagna](../politics-vote-effect-optimizations.md#proposte-successive):
  profilazione browser per sottostadio, uniformi/campionatori indipendenti,
  cache su disco dei soli conteggi, validazione dei delta, consumer legali
  compatti; valutare poi kernel numerici/Wasm e scrutinio incrementale.
- [ ] Versionare le nuove implementazioni numeriche/stream e verificarne la
  distribuzione e la riproducibilità, senza richiedere identità con i vecchi
  draw. Conservare modello teorico, legge, interpretazioni e accoppiamento
  dichiarato delle coppie, oltre a tutti i controlli di copertura/diagnostica.
- [ ] Concordare i confronti lunghi da far eseguire a Luca dopo le misure mirate.
  Non convertire il 3,70× del prototipo sintetico in uno speedup del workflow.

### VE-07 — Miglioramento UI dopo la valutazione manuale di Luca

- [ ] Raccogliere la valutazione manuale della pagina e definire le modifiche.
- [ ] Migliorare presentazione, confronto, progressi e interazioni in base a
  quella valutazione; verificare accessibilità, mobile, errori, refresh e assenza
  di ricalcolo per cambi di vista o preferenze.

### VE-08 — Campagne finali sulle quattro combinazioni

- [ ] Dopo VE-06 e VE-07, estendere il runner a selettori espliciti per
  riforma/M01, riforma/M02, Rosatellum/M01 e Rosatellum/M02.
- [ ] Concordare worker sicuri e obiettivi prestazionali alla luce delle misure;
  preparare i comandi completi con almeno 1.000 simulazioni e liste reali.
- [ ] Luca esegue le quattro campagne in sequenza. Verificare tempi, memoria,
  storage, eventi, copertura e risultati senza allentare i criteri legali
  esistenti. Aggiungere le prove misurate di annullamento/ripresa appropriate.
- [ ] Registrare esiti effettivi e limiti nelle history, aggiornando guide e TODO.

Durante l'implementazione eseguire soltanto test mirati e i controlli appropriati
alle modifiche (`npm run check` per componenti e TypeScript, build/base smoke
quando si introduce la route). Per questo piano documentale basta la verifica
dei riferimenti e del diff; non richiede rigenerazione dati o campagne.

## Costi e limiti dichiarati

Il lavoro dominante del percorso attuale è circa
$2N(T_{\mathrm{voti}}+T_{\mathrm{assemblaggio}})+NT_{\mathrm{base}}+N\sum_{\ell=1}^{L}(T_{\mathrm{perturbazione},\ell}+T_{\mathrm{controfattuale},\ell})$,
oltre a preparazione, conteggi, proiezioni, aggregazione e I/O. La pianificazione
esegue il primo passaggio di generazione e assemblaggio, senza scrutini; il
secondo rigenera l'input per base e alternative. Questa somma descrive lavoro
cumulato, non il tempo trascorso con un pool concorrente. Il fitting M02 è necessario soltanto
se non è disponibile preparazione compatibile. Rendere espliciti questi costi;
non richiedere prima una campagna ordinaria di $N$ simulazioni, che aggiungerebbe
un'esecuzione ridondante al percorso dell'utente.

Limitare gli indicatori riduce memoria, serializzazione e lavoro di presentazione,
ma non elimina gli scrutini controfattuali. La baseline riforma/M02 ha misurato
18.000 chiamate di scrutinio e circa 2h13m con quattro worker: non è un limite
generale né una misura delle altre tre coppie. I tempi dello scrutinio includono
validazione e copie; il loro peso preciso resta da profilare. $K=10$ riduce la
scala dell'intervento, non il numero di scrutini.

Le probabilità sono condizionate al modello, allo scenario, al territorio e
all'intervento dichiarati. Gli intervalli Monte Carlo non includono l'incertezza
strutturale del modello. Incrementi limitati, eventi rari e analisi incomplete
mantengono la loro informazione senza essere trasformati in certezze o esclusi
perché inferiori a $K$.
