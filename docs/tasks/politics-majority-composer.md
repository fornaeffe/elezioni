# Compositore di maggioranze: piano di implementazione

Stato: implementato il 26 dicembre 2026, con verifiche mirate riportate nella
[history](../history/2026/2026-12-26-majority-composer-implementation.md).
Questo documento conserva i contratti condivisi della sezione; i suggerimenti
seguono il [criterio attuale](politics-majority-search.md).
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

Nella vista aggregata il denominatore $N$ resta il numero di simulazioni richieste. Ogni esito è:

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

## Singola simulazione nel Parlamento

Il filtro «Simulazione (vuoto = tutte)», prima di «Svuota selezione», accetta
un ID originale intero da 1 al numero di simulazioni richieste. Vuoto mantiene
la vista aggregata; un valore non valido mostra un errore vicino al campo e
sospende la visualizzazione. La selezione delle unità sopravvive al cambio ID,
ramo e raggruppamento; «Svuota selezione» non cambia il filtro della simulazione.
Il filtro riguarda soltanto Parlamento e maggioranze, non le altre statistiche
o il filtro manuale delle tabelle.

Con un ID selezionato, grafico, legenda e riepiloghi mostrano gli eletti di
quell’esito, senza arrotondamenti statistici, medie, mediane o percentuali di
maggioranza. Ogni ramo e l’eventuale indicatore congiunto mostrano «sì», «no» o
«non determinabile» secondo le stesse regole conservative sopra; nel centro del
grafico l’ultimo stato è abbreviato «n.d.», con spiegazione nel tooltip.
Gli eletti esatti possono essere zero; gli eletti incompleti con confermati
positivi sono «≥», mentre un conteggio interamente sconosciuto è «n.d.».
Una simulazione mancante conserva il suo ID e non diventa uno zero.

`MajorityCatalogue.requested` conserva il denominatore originale;
`simulation` identifica il filtro e `majoritySampleCount` vale uno nella vista
singola. Le `observations` per unità/ramo sono distinte dalle `means` aggregate.
Le serie interne contengono una sola osservazione, letta dalla chiave IndexedDB
`[resultId, series, simulation]`; i callback del nucleo leggono l’indice di
campione, da 1, non l’ID originale. `MajorityResult.requested` conta gli esiti
valutati (uno in questa modalità) e riporta separatamente `simulation`.
Le ricette e le regole sulle differenze Rosatellum rimangono condivise.

La ricerca nasconde i livelli e applica internamente il livello 1 al solo
campione selezionato: cerca nuclei di maggioranza minimi nei vincoli scelti.
Le schede e il ruolo dei membri mostrano esiti, senza guadagni di probabilità.
Cambiare ID o tornare alla vista aggregata distrugge il lavoro precedente,
annulla la ricerca sul client/sessione originali e ne scarta gli aggiornamenti
tardivi. La nuova vista parte senza suggerimenti e con la configurazione
predefinita della ricerca.

Le sezioni «Eletti medi e percentuali sui voti validi» e «Seggi della singola
simulazione» sono rimosse, insieme al collegamento dai messaggi ai risultati e
alla relativa navigazione di ritorno. Restano messaggi e ID consultabili,
esportazione e filtro manuale delle tabelle. Il dettaglio grafico per categoria
e stato dei seggi non è trasferito nel Parlamento: i dati restano nelle tabelle,
in attesa di una futura ispezione approfondita.
L’avviso sugli archivi precedenti con affiliazioni non ricostruibili resta nel
Parlamento, anche dopo la rimozione dei grafici ridondanti.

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
| `web/src/lib/politics/stored-majorities.ts` | Adattatori delle due leggi, lettura paginata o puntuale del campione selezionato, allineamento per ID, calcolo e ricerca dei suggerimenti nel worker. |
| `web/src/lib/workers/result-service.ts` | Azioni tipizzate `statistics-majority` e `statistics-majority-suggestions`, integrate con controllo proprietario, gestione dei lavori ed errori esistenti. |
| `web/src/lib/core/statistics-cache.ts` | Riutilizzare `samples`/pagine e fingerprint della cache; aggiungere helper solo se necessari per una lettura condivisa efficiente. |
| `web/src/lib/politics/PoliticsParliament.svelte` | Sezione Parlamento, filtri con svuotamento della selezione, catalogo e unica selezione condivisa. |
| `web/src/lib/politics/parliament.ts` | Gruppi del grafico dalle unità disgiunte del catalogo, stati di selezione e toggle di gruppi completi/parziali. |
| `web/src/lib/results/ParliamentChart.svelte` | Pallini interattivi, anelli di selezione e pulsanti accessibili della legenda; nessuna logica elettorale. |
| `web/src/lib/politics/PoliticsMajorityStats.svelte` | Indicatori della selezione e montaggio di `PoliticsMajoritySuggestions.svelte`, che possiede ricerca, progressione e interruzione. |
| `PoliticsResultStatistics.svelte` | Montare il Parlamento nelle statistiche. Il worker legge i metadati dello scenario eseguito dal record autenticato. |

L'infrastruttura corrente da riusare è `ensureStatistics` in
`reform-2026/stored-statistics.ts`: indicizza già le osservazioni nazionali in
IndexedDB anche per il Rosatellum. `reform-2026/result-series.ts` conserva
`Elected` distinto da `Confirmed`; `execution/result-presentation.ts` documenta
la differenza fra liste plurinominali e sostegni Rosatellum.
`parliament.ts` usa le medie normalizzate o le osservazioni singole del catalogo per rappresentare le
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

Usare gli stessi fingerprint per invalidare eventuali risultati derivati.
Il compositore manuale accumula una unità per volta per ID di simulazione:
memoria O(N), senza conservare archivi o dati comunali. La ricerca dei nuclei
legge tutte le unità una volta e conserva nel worker la matrice O(unità × N),
riutilizzandola per valutare tutte le combinazioni senza riletture per candidato.
Non conservare questa matrice dopo la conclusione o interruzione del lavoro.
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
  indicatore congiunto. Soglia e perimetro vicini ai valori; nella vista aggregata
  mediana distinta dalla probabilità. Con gruppo vuoto chiedere di selezionare
  almeno una voce.
- Pulsante «Mostra combinazioni suggerite» per avviare separatamente la ricerca;
  ogni riga riporta componenti, indicatori della modalità attiva per ramo e
  congiunti, e azione «Usa questa combinazione».
- `$state` per le scelte, `$derived` per selezione normalizzata e richieste;
  blocco await o derived asincrono con gestione locale di attesa ed errore.
  Nessuna mutazione di stato dentro `$effect`. Rendere riconoscibili risultati
  in aggiornamento e impedire che risposte vecchie siano mostrate per nuove scelte.
- Riutilizzare `ResultFilters`, token e contratto degli errori. Errori localizzati
  una volta al confine UI e annunci accessibili senza spostare il focus.
- Il cambio sessione resetta le scelte grazie al confine keyed già presente nel
  workspace. Conservare le scelte chiudendo la sezione; non aggiungere persistenza
  allo scenario o agli archivi in questa implementazione.

## Suggerimenti

Il precedente criterio per cardinalità e seggi medi è stato sostituito dalla
[ricerca progressiva dei nuclei minimi per probabilità](politics-majority-search.md).
Quel documento è il riferimento per livelli, certificazione, copertura,
famiglie, prestazioni e protocollo degli aggiornamenti; qui rimangono i
contratti condivisi del compositore e delle unità di seggio.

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
- ricerca confrontata con enumerazione indipendente, minimalità ai livelli
  scelti, probabilità congiunta distinta da medie e marginali, rinforzi,
  ricomposizioni e copertura incompleta; dettagli nel contratto della ricerca;
- progressione, interruzione e errore tardivo conservando i nuclei certificati,
  risposte obsolete dopo cambio sessione e identità con il calcolo manuale;
- UI con tastiera, larghezza 360 px, riapertura, reset su cambio sessione e
  assenza di richieste per suggerimenti non ancora aperti.

Comandi delle verifiche mirate, da `web/`:

```powershell
npm run check
npm test -- src/lib/politics/majority.test.ts src/lib/politics/majority-search.test.ts src/lib/politics/stored-majorities.test.ts
npx playwright test --config playwright.majority.config.ts
```

Le fixture browser verificano la UI e il percorso IndexedDB–worker con 1.000
simulazioni sintetiche per legge, senza fitting. Le campagne lunghe o acceptance
complete restano a lancio esplicito di Luca; questi controlli mirati non
costituiscono accettazione di produzione. Esiti e limiti sono nella history.
