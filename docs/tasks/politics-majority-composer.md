# Compositore di maggioranze: piano di implementazione

Stato: implementato il 26 dicembre 2026, con verifiche mirate riportate nella
[history](../history/2026/2026-12-26-majority-composer-implementation.md).
Questo documento conserva il criterio concordato e i contratti della sezione.
L’interfaccia è stata successivamente integrata nel Parlamento: si veda la
[verifica della selezione dal grafico](../history/2026/2026-12-26-parliament-majority-selection.md).

## Obiettivo e perimetro

Consentire di selezionare un gruppo di liste nei risultati politici e mostrare:

- probabilità di maggioranza alla Camera e al Senato;
- probabilità di maggioranza contemporanea nei due rami;
- mediana dei seggi del gruppo, separata per ramo;
- copertura dei dati e significato degli esiti incompleti;
- combinazioni suggerite, riutilizzabili nel compositore.

Supportare riforma 2026 e Rosatellum nel workspace politico comune, usando lo
scenario **eseguito** del risultato selezionato. Nessuna modifica a generazione,
scrutinio, scenari o archivi canonici; nessuna dipendenza dal rinnovo regionale.
Le combinazioni descrivono disponibilità numerica di seggi, senza valutare la
fattibilità politica di un accordo.

## Definizioni concordate e conteggi

Luca ha scelto la maggioranza dei **seggi simulati**, con ambito e soglia
espliciti. La soglia è $T_c=\lfloor D_c/2\rfloor+1$, dove $D_c$ è la dotazione
del ramo nel perimetro simulato: attualmente 392/196 seggi e soglie 197/99.
Estero e senatori a vita sono esclusi. La soglia non diminuisce quando alcuni
seggi rimangono vacanti o quando uno scrutinio è incompleto.

Ricavare la dotazione dai contratti di esecuzione/dotazione del risultato;
centralizzare l'adattamento per legge. Non ricavarla dalla somma degli eletti,
né dai massimi osservati. Per archivi privi di dotazioni sufficienti, usare
solo un contratto di versione riconosciuto; altrimenti indicatore non disponibile.

Per ogni simulazione $i$ e ramo $c$, sommare i seggi delle unità selezionate
nella **stessa** simulazione, ottenendo $S_{i,c}$. Non sommare mediane delle
singole liste e non usare i seggi medi per stimare probabilità. La maggioranza
congiunta richiede entrambe le soglie nello stesso ID di simulazione; non è il
prodotto delle probabilità marginali. Un rinnovo di un solo ramo non ha un
indicatore congiunto.

Il denominatore $N$ resta il numero di simulazioni richieste. Ogni esito è:

- successo se il totale esatto, o il minimo confermato, raggiunge la soglia;
- insuccesso se il totale è esatto e inferiore alla soglia;
- sconosciuto negli altri casi, comprese simulazioni mancanti.

Per l'indicatore congiunto: successo con due successi, insuccesso con almeno
un insuccesso, sconosciuto altrimenti. Mostrare successi/$N$; usare «≥» quando
rimangono esiti sconosciuti e dichiarare quanti sono. Zero successi con tutti
gli esiti sconosciuti va presentato come «n.d.», con copertura, non come 0% esatto.

La mediana usa soltanto totali **esatti**, con quantile R type-7 già adottato
dal progetto. Con copertura parziale, etichetta «Mediana sugli esiti disponibili
(k/N)»; con nessun totale esatto, «n.d.». Non promuovere i minimi confermati a
totali esatti e non chiamare questa mediana una stima su tutte le simulazioni.
Gli esiti esatti comprendono anche quelli senza maggioranza.

## Unità selezionabili e proprietà dei seggi

Separare le unità di conteggio, che non si sovrappongono, dalle scorciatoie di
selezione. Identità e appartenenze provengono dallo scenario eseguito; usare gli
ID, mai nomi o colori, per unire Camera e Senato. Una lista non presente in un
ramo vale zero solo se l'assenza è certificata dal contratto di quello scenario;
una riga statistica mancante non dimostra uno zero.

**Riforma:** usare le serie nazionali per lista con affiliazione personale finale,
includendo premio, recuperi e territori speciali già presenti nel totale.
Le coalizioni sono scorciatoie per selezionare le liste aderenti: non sommare
anche le serie `subject`, che hanno una proprietà legale diversa. Mostrare
separatamente l'eventuale unità «Senza affiliazione dichiarata», selezionabile
esplicitamente e ammessa nei suggerimenti secondo le regole sotto. Gli archivi con affiliazione
non ricostruibile mantengono tale limite e i relativi esiti sconosciuti.

**Rosatellum:** le serie archiviate per lista contengono solo i plurinominali;
normalizzarle nelle unità del compositore distinguendo i due casi:

- **Lista coalizzata:** l'unità lista comprende i suoi plurinominali. Gli
  uninominali della coalizione costituiscono una unità separata «Uninominali
  sostenuti da …», interna alla coalizione e non attribuita alle liste aderenti.
  Per simulazione, il suo totale si ricava dalla differenza tra il totale del
  sostegno e i plurinominali delle liste aderenti, quando tutti i dati necessari
  sono disponibili. Non dedurlo sottraendo limiti inferiori indipendenti; per
  dati insufficienti, l'unità rimane sconosciuta.
- **Lista non coalizzata:** una sola unità lista comprende sia i plurinominali
  sia i suoi uninominali. Usare il totale della corrispondente serie di sostegno,
  che li include già; non sommarvi nuovamente la serie dei plurinominali. Non
  esporre né contare una unità uninominale separata per quella lista.

Una scorciatoia di coalizione seleziona tutte le liste e la corrispondente unità
uninominale; selezionare una sola lista coalizzata non le attribuisce gli
uninominali della coalizione.
Permettere di includere esplicitamente l'unità uninominale, spiegandone la
proprietà. Selezionare una lista non coalizzata include invece automaticamente
tutti i suoi eletti, senza una seconda selezione o una scorciatoia aggiuntiva.
Questa normalizzazione vale per l'intera sezione: selezione manuale, numero
di unità, medie, probabilità, mediane e ricerca dei suggerimenti. Selezioni
sovrapposte sono deduplicate sulle unità atomiche.

## Architettura e integrazione

| Punto | Intervento previsto |
| --- | --- |
| `web/src/lib/politics/majority.ts` | Tipi, risoluzione delle selezioni, somma per simulazione, classificazione e mediane: funzioni TypeScript pure e testate. |
| `web/src/lib/politics/stored-majorities.ts` | Adattatori delle due leggi, lettura paginata dei campioni, allineamento per ID, calcolo e ricerca dei suggerimenti nel worker. |
| `web/src/lib/workers/result-service.ts` | Azioni tipizzate `statistics-majority` e `statistics-majority-suggestions`, integrate con controllo proprietario, gestione dei lavori ed errori esistenti. |
| `web/src/lib/core/statistics-cache.ts` | Riutilizzare `samples`/pagine e fingerprint della cache; aggiungere helper solo se necessari per una lettura condivisa efficiente. |
| `web/src/lib/politics/PoliticsParliament.svelte` | Sezione Parlamento, filtri con svuotamento della selezione, catalogo e unica selezione condivisa. |
| `web/src/lib/politics/parliament.ts` | Gruppi del grafico dalle unità disgiunte del catalogo, stati di selezione e toggle di gruppi completi/parziali. |
| `web/src/lib/results/ParliamentChart.svelte` | Pallini interattivi, anelli di selezione e pulsanti accessibili della legenda; nessuna logica elettorale. |
| `web/src/lib/politics/PoliticsMajorityStats.svelte` | Sottosezione del Parlamento: indicatori, suggerimenti, applicazione della selezione e annullamento della ricerca. |
| `PoliticsResultStatistics.svelte` | Montare il Parlamento prima dei risultati medi. Il worker legge i metadati dello scenario eseguito dal record autenticato. |

L'infrastruttura corrente da riusare è `ensureStatistics` in
`reform-2026/stored-statistics.ts`: indicizza già le osservazioni nazionali in
IndexedDB anche per il Rosatellum. `reform-2026/result-series.ts` conserva
`Elected` distinto da `Confirmed`; `execution/result-presentation.ts` documenta
la differenza fra liste plurinominali e sostegni Rosatellum.
`parliament.ts` usa le medie normalizzate del catalogo per rappresentare le
stesse unità selezionate: non ricalcola gli uninominali dai riepiloghi, né
fornisce probabilità o mediane del gruppo. Nella riforma la vista per coalizione
somma le affiliazioni finali delle liste aderenti, non le serie di titolarità
elettorale `subject`. L’unità senza affiliazione resta separata in entrambe le
viste. Medie mancanti restano `n.d.` in legenda, distinte dagli zeri certificati;
le somme con dati parziali sono minimi dei valori disponibili.

Restituire alla UI solo catalogo e aggregati: dotazioni/soglie, conteggi di
successi/insuccessi/sconosciuti, mediane e coperture per ramo e congiunte,
composizione normalizzata e informazioni sulla ricerca dei suggerimenti.
Validare ID e compatibilità della selezione nel worker. Non trasferire al main
thread le matrici di tutte le simulazioni o le tabelle degli archivi.

Usare gli stessi fingerprint per invalidare eventuali risultati derivati;
condividere letture già in corso e limitare la cache in memoria alla sessione
attiva. Il compositore manuale può accumulare per ID di simulazione e usare
istogrammi dei totali per le mediane: memoria O(N + D), senza conservare archivi
o dati comunali. Per i suggerimenti, scegliere prima le combinazioni usando
soltanto le medie delle unità; leggere i campioni per simulazione solo per le
venti finaliste al massimo. Condividere le letture tra queste combinazioni e
processarle in lotti se necessario, senza caricare una matrice di tutti gli
esiti per esplorare le combinazioni.
Non introdurre una migrazione degli archivi o un nuovo database per questa vista.

## Interfaccia e reattività

- L’evidenziazione al passaggio del puntatore conserva l’ultimo gruppo incontrato
  negli spazi tra i pallini; cambia incontrando un altro gruppo e si cancella
  entrando nel semicerchio centrale o uscendo dal grafico. La geometria dell’area
  centrale proviene dal layout. Hover, selezione e focus rimangono indipendenti.
- «Maggioranza selezionata» è una sottosezione visibile del `ResultSection`
  Parlamento, aperto inizialmente. Caricare il solo catalogo all’apertura della
  vista; aggregare i campioni solo con selezione non vuota e Parlamento aperto.
  La ricerca dei suggerimenti richiede sempre un’azione esplicita.
- Cliccare un pallino seleziona/deseleziona la lista o, nella vista per coalizioni,
  tutte le unità della coalizione, inclusi gli uninominali Rosatellum. Una coalizione
  parziale viene prima completata, poi deselezionata. Anelli continui e tratteggiati
  distinguono selezione completa e parziale, conservando i colori dei soggetti.
- I pulsanti nativi della legenda offrono la stessa azione da tastiera o tocco,
  con stato premuto anche misto; includono gruppi con zero seggi o media `n.d.`.
  Nessuna fermata di tabulazione sui singoli pallini. «Svuota selezione», nei
  filtri del Parlamento, e l’applicazione di un suggerimento aggiornano lo stesso insieme di ID.
  Nessuna selezione iniziale implicita; ramo e raggruppamento non la modificano.
- Risultati Camera/Senato affiancati quando possibile, impilati su mobile, più
  probabilità congiunta. Soglia e perimetro vicini ai valori; mediana distinta
  dalla probabilità. Con gruppo vuoto chiedere di selezionare almeno una voce.
- Pulsante «Mostra combinazioni suggerite» per avviare separatamente la ricerca;
  ogni riga riporta componenti, probabilità e mediane per ramo, probabilità
  congiunta e azione «Usa questa combinazione».
- `$state` per le scelte, `$derived` per selezione normalizzata e richieste;
  blocco await o derived asincrono con gestione locale di attesa ed errore.
  Nessuna mutazione di stato dentro `$effect`. Rendere riconoscibili risultati
  in aggiornamento e impedire che risposte vecchie siano mostrate per nuove scelte.
- Riutilizzare `ResultFilters`, token e contratto degli errori. Errori localizzati
  una volta al confine UI e annunci accessibili senza spostare il focus.
- Il cambio sessione resetta le scelte grazie al confine keyed già presente nel
  workspace. Conservare le scelte chiudendo la sezione; non aggiungere persistenza
  allo scenario o agli archivi in questa implementazione.

## Suggerimenti: criterio di selezione

Il criterio indicato da Luca sostituisce la precedente ricerca per blocchi con
limiti 12/5.000. Proporre **al massimo venti combinazioni**, cercando per numero
crescente di unità e ordinando ciascuna classe per eletti medi complessivi
decrescenti. Non usare la probabilità per riordinare o filtrare i suggerimenti.

### Unità, medie e soglie

Una unità è una voce selezionabile del compositore: lista (inclusi i propri
uninominali se non coalizzata), gruppo di candidati uninominali di una coalizione
o eventuale gruppo «Senza affiliazione dichiarata». Una coalizione
non è una unità aggiuntiva: è un insieme di unità atomiche. Unire per identità
stabile le voci dei due rami; una stessa lista conta come una unità, non due.
Il criterio minimizza quindi il numero di **unità**, non necessariamente quello
di liste. Non aggiungere filtri di esclusione per tipo di unità rispetto alle
regole delle classi sotto.

La media di una combinazione è la somma delle medie delle sue unità disgiunte.
Per un rinnovo congiunto, ammetterla solo se raggiunge almeno 197 eletti medi
alla Camera **e** 99 al Senato. Per ordinare, «media complessiva» indica la
somma dei due totali medi; per un rinnovo singolo usare il solo ramo rinnovato.
Risolvere le parità tramite la sequenza ordinata degli ID delle unità.
Il confronto è con la soglia inclusa (`>=`), senza arrotondare le medie.

Raggiungere la soglia in media non garantisce una probabilità di maggioranza
superiore al 50%. Le probabilità e le mediane riportate nella proposta rimangono
quelle calcolate sulle singole simulazioni, con le coperture definite sopra.

Con dati incompleti, usare un minimo medio confermato solo quando dimostrabile
per ciascuna unità, con denominatore comune $N$, e dichiarare che ammissione e
ordine sono basati su questi minimi conservativi. Non sottrarre limiti inferiori
indipendenti per costruire uninominali: occorre la proprietà dei conteggi
confermati sul medesimo insieme di seggi. Un valore non ricostruibile non è zero
e non può servire ad ammettere una combinazione. Il risultato della ricerca
deve segnalare la copertura incompleta.

### Classi, nell'ordine richiesto

1. **Una unità:** l'eventuale singola **lista** che da sola raggiunge le soglie.
   Questa classe non propone un gruppo uninominale o senza affiliazione da solo.
2. **Due unità:** tutte le coppie della stessa coalizione, oppure due liste
   singole non coalizzate, purché raggiungano le soglie. Il secondo caso riguarda
   proprio due liste, non due unità autonome di qualsiasi tipo.
3. **Tre unità:** tutte le terne interne a una stessa coalizione, oppure terne
   che comprendono coalizioni solo interamente, oltre a eventuali unità autonome.
4. **Quattro unità e successive:** applicare la stessa regola delle terne,
   aumentando la cardinalità fino a venti proposte o all'esaurimento delle unità.

Per ogni classe applicare l'ordine per media complessiva decrescente e prendere
solo le combinazioni necessarie a riempire i posti rimasti. Non passare alla
classe successiva se sono già state selezionate venti proposte. Non fermarsi
alle prime venti combinazioni incontrate durante un'enumerazione non ordinata.
Se le proposte ammissibili sono meno di venti, mostrarle senza riempitivi.

«Stessa coalizione» richiede un ID di coalizione comune effettivo: l'assenza di
coalizione non rende tutte le unità autonome membri della stessa coalizione.
«Coalizione intera» comprende tutte le sue unità selezionabili, incluso il
gruppo uninominale quando presente. Gli uninominali di una lista autonoma sono
parte dell'unica unità di quella lista, anche ai fini della cardinalità delle
combinazioni. Il gruppo senza affiliazione rimane una unità autonoma: non
attribuirgli una coalizione fittizia. Le unità senza affiliazione non possono completare artificialmente
una coalizione parziale. Le regole strutturali non dipendono dai seggi medi
nulli o positivi delle singole unità.

Una coalizione di tre unità più una lista autonoma appartiene alla classe di
quattro unità. Due unità di quella coalizione più la lista autonoma sono escluse.
Una coppia di unità autonome che non siano entrambe liste è esclusa dalla classe
due, anche se entrambe selezionabili manualmente: è l'asimmetria espressamente
presente nella proposta di Luca. Non estendere implicitamente quella classe.

Non eliminare una combinazione solo perché contiene una maggioranza più piccola
già proposta: il criterio richiesto ordina per cardinalità e media, senza
richiedere l'irriducibilità. Deduplicare invece insiemi identici raggiunti tramite
più percorsi di costruzione.

### Ricerca efficiente e limiti

La selezione usa soltanto un riepilogo O(U) di medie e appartenenze, senza
rileggere le simulazioni per ogni combinazione candidata. Generare direttamente
i sottoinsiemi interni alle coalizioni e, separatamente, unioni di coalizioni
intere e unità autonome; in questo secondo caso la cardinalità è la somma delle
unità contenute, non il numero di blocchi scelti.

Per ogni cardinalità conservare solo le migliori combinazioni necessarie a
riempire i posti rimasti. Usare limiti superiori sicuri sulle medie ottenibili
con le unità ancora disponibili per scartare rami che non possono raggiungere
entrambe le soglie o migliorare l'ultima proposta conservata. Queste potature
devono preservare esattamente il criterio; nessuna selezione greedy sostitutiva.
Calcolare probabilità e mediane solo dopo aver fissato le finaliste.

Il limite di venti riguarda l'output, non garantisce un tempo costante: nel caso
peggiore il numero di combinazioni resta esponenziale, soprattutto se le proposte
sono meno di venti. Verificare i costi con le dimensioni reali del catalogo e
fixture avverse; eseguire nel worker, suddividere il lavoro e permettere
l'annullamento. Non applicare un tetto arbitrario alle combinazioni esaminate
presentando poi la selezione come completa. Un'interruzione deve dichiarare la
ricerca incompleta e non spacciare le righe parziali per le prime venti secondo
il criterio.

## Sequenza di lavoro e criteri di completamento

1. **Contratti e nucleo.** Formalizzare dotazioni, unità disgiunte, assenze note,
   esiti sconosciuti e statistiche. Testare gli adattatori riforma/Rosatellum e
   archivi compatibili. Il totale del gruppo deve coincidere con una somma
   indipendente dei seggi sulle fixture complete, senza doppio conteggio.
2. **Worker e compositore manuale.** Integrare letture paginate e azione
   dedicata; aggiungere sezione, selezione, mediane e probabilità congiunta.
   Verificare cambio sessione, risposte fuori ordine e attesa/errore locali.
3. **Suggerimenti.** Implementare la ricerca descritta sopra sul medesimo nucleo;
   verificare determinismo, deduplicazione, limiti, prestazioni e applicazione
   della riga al compositore. Nessuna seconda formula per le probabilità.
4. **Documentazione e verifica.** Aggiornare la guida politica e le definizioni
   dei risultati; registrare esiti e limiti in history. Spuntare il TODO solo
   dopo completamento e verifica dei due incrementi.

Test mirati da aggiungere:

- soglie 196/197 e 98/99; dotazione invariata con seggi vacanti;
- somme per ID con correlazioni che rendono errata la somma delle mediane e il
  prodotto delle probabilità; mediana con numerosità pari, anche frazionaria;
- zero esatto, `null`, righe/simulazioni mancanti, minimo già sopra soglia,
  Camera sconosciuta con Senato fallito e altre combinazioni congiunte;
- maggioranza con liste di coalizioni diverse, premio/recuperi, unità senza
  affiliazione, Rosatellum con selezione parziale e scorciatoie sovrapposte;
- lista Rosatellum non coalizzata: una sola voce e una sola unità nei
  suggerimenti, totale comprensivo dei propri uninominali senza doppio conteggio,
  coerenza di medie/probabilità/mediane con la selezione manuale; uninominali
  di coalizione sempre separati dalle liste aderenti e interni alla coalizione;
- assenza certificata in un ramo, rinnovo singolo, archivio con affiliazioni
  incomplete, ID invalidi e accesso a risultati di altro proprietario;
- ricerca confrontata con enumerazione completa su piccoli esempi indipendenti:
  classi per cardinalità, regola speciale delle coppie, coalizioni complete
  comprensive degli uninominali, unità senza affiliazione, combinazioni con
  medie nulle, parità, arresto a venti e meno di venti proposte;
- potature che preservano la selezione e l'ordine, copertura incompleta,
  interruzione dichiarata, ordinamento per somma delle medie dei due rami,
  maggioranza media distinta da probabilità e identità dei risultati fra
  suggerimento e selezione manuale;
- UI con tastiera, larghezza 360 px, riapertura, reset su cambio sessione e
  assenza di richieste per suggerimenti non ancora aperti.

Comandi delle verifiche mirate, da `web/`:

```powershell
npm run check
npm test -- src/lib/politics/majority.test.ts src/lib/politics/stored-majorities.test.ts
npx playwright test --config playwright.majority.config.ts
```

Le fixture browser verificano la UI e il percorso IndexedDB–worker con 1.000
simulazioni sintetiche per legge, senza fitting. Le campagne lunghe o acceptance
complete restano a lancio esplicito di Luca; questi controlli mirati non
costituiscono accettazione di produzione. Esiti e limiti sono nella history.
