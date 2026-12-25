# Compositore di maggioranze: piano di implementazione

Stato: proposta di implementazione, 25 dicembre 2026. La funzionalità non è
implementata. Origine: [TODO](../../TODO.md), prima voce di «Future work».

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
esplicitamente ma esclusa dai suggerimenti politici. Gli archivi con affiliazione
non ricostruibile mantengono tale limite e i relativi esiti sconosciuti.

**Rosatellum:** le serie per lista contengono solo i plurinominali. Aggiungere
unità esplicite «Uninominali sostenuti da …», appartenenti al sostegno di
coalizione/lista singola. Per simulazione, il loro totale si ricava dalla
differenza tra il totale del sostegno e i plurinominali delle liste aderenti,
quando tutti i dati necessari sono disponibili. Non ripartire gli uninominali
fra le liste e non dedurne il valore sottraendo limiti inferiori indipendenti.
Per dati insufficienti, l'unità rimane sconosciuta.

Una scorciatoia di coalizione seleziona tutte le liste e la corrispondente unità
uninominale; selezionare una sola lista non le attribuisce gli uninominali.
Permettere di includere esplicitamente l'unità uninominale, spiegandone la
proprietà. Anche per una lista singola il relativo sostegno va incluso dalla
scorciatoia. Selezioni sovrapposte sono deduplicate sulle unità atomiche.

## Architettura e integrazione

| Punto | Intervento previsto |
| --- | --- |
| `web/src/lib/politics/majority.ts` | Tipi, risoluzione delle selezioni, somma per simulazione, classificazione e mediane: funzioni TypeScript pure e testate. |
| `web/src/lib/politics/stored-majorities.ts` | Adattatori delle due leggi, lettura paginata dei campioni, allineamento per ID, calcolo e ricerca dei suggerimenti nel worker. |
| `web/src/lib/workers/result-service.ts` | Azioni tipizzate `statistics-majority` e `statistics-majority-suggestions`, integrate con controllo proprietario, gestione dei lavori ed errori esistenti. |
| `web/src/lib/core/statistics-cache.ts` | Riutilizzare `samples`/pagine e fingerprint della cache; aggiungere helper solo se necessari per una lettura condivisa efficiente. |
| `web/src/lib/politics/PoliticsMajorityComposer.svelte` | Selezione, scorciatoie, stati di caricamento/errore, indicatori e tabella dei suggerimenti. |
| `PoliticsSessionResults.svelte` / `PoliticsResultStatistics.svelte` | Passare i metadati dello scenario eseguito e inserire la sezione dopo «Parlamento», prima dei risultati medi. |

L'infrastruttura corrente da riusare è `ensureStatistics` in
`reform-2026/stored-statistics.ts`: indicizza già le osservazioni nazionali in
IndexedDB anche per il Rosatellum. `reform-2026/result-series.ts` conserva
`Elected` distinto da `Confirmed`; `execution/result-presentation.ts` documenta
la differenza fra liste plurinominali e sostegni Rosatellum.
`parliament.ts` offre un precedente di conteggio degli uninominali, ma lavora
su riepiloghi: non può fornire probabilità o mediane del gruppo.

Restituire alla UI solo catalogo e aggregati: dotazioni/soglie, conteggi di
successi/insuccessi/sconosciuti, mediane e coperture per ramo e congiunte,
composizione normalizzata e informazioni sulla ricerca dei suggerimenti.
Validare ID e compatibilità della selezione nel worker. Non trasferire al main
thread le matrici di tutte le simulazioni o le tabelle degli archivi.

Usare gli stessi fingerprint per invalidare eventuali risultati derivati;
condividere letture già in corso e limitare la cache in memoria alla sessione
attiva. Il compositore manuale può accumulare per ID di simulazione e usare
istogrammi dei totali per le mediane: memoria O(N + D), senza conservare archivi
o dati comunali. Per i suggerimenti, caricare una volta le sole serie nazionali
necessarie in strutture compatte, con budget di memoria esplicito; oltre il
budget rinunciare ai suggerimenti, conservando il compositore manuale.
Non introdurre una migrazione degli archivi o un nuovo database per questa vista.

## Interfaccia e reattività

- `ResultSection` «Compositore di maggioranze», inizialmente chiuso. Avviare il
  lavoro aggiuntivo alla prima apertura; nessun costo di ricerca dei suggerimenti
  durante l'apertura della pagina politica.
- Checkbox native con etichette delle liste, scorciatoie di coalizione e
  «Svuota selezione». Unità aggiuntive identificate come tali, senza colori che
  costituiscano l'unica distinzione. Nessuna selezione iniziale implicita.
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

## Suggerimenti: fattibilità e politica proposta

I dati consentono il calcolo esatto di ciascuna combinazione esaminata. La
ricerca completa cresce invece come $2^L-1$: non promettere enumerazione
illimitata né chiamare esaustiva una ricerca limitata.

Proposta per il secondo incremento:

1. Costruire blocchi disgiunti dalle coalizioni dello scenario e dalle liste
   singole, usando la stessa normalizzazione del compositore. Nel Rosatellum
   includere il rispettivo sostegno uninominale; nella riforma usare le affiliazioni
   finali delle liste. Escludere «Altre liste» prive di candidati e unità senza
   affiliazione. Nessuna lista di accordi politici codificata a mano.
2. Con al massimo 12 blocchi esaminare tutti i sottoinsiemi (massimo 4.095).
   Oltre 12, esaminare i singoli blocchi e le unioni di due o tre blocchi, con
   un limite di 5.000 combinazioni valutate. Ordine di enumerazione stabile per
   ID, budget e modalità di ricerca dichiarati. Le divisioni interne alle
   coalizioni restano esplorabili manualmente in ogni caso.
3. Conservare combinazioni con almeno un successo congiunto confermato (oppure
   nel solo ramo rinnovato). Eliminare un insieme se un suo sottoinsieme
   esaminato raggiunge gli stessi successi confermati con copertura non peggiore.
   Non chiamarle «maggioranze minime»: non sono necessariamente tali per tutti
   gli esiti né oltre l'universo esplorato.
4. Ordinare per probabilità congiunta confermata decrescente, poi per copertura,
   numero di liste crescente e ID stabile; mostrare al massimo 20 righe.
   Evidenziare le probabilità minime quando gli esiti sono incompleti; non
   confrontare una percentuale condizionata agli esiti noti con una su $N$.
5. Se non emergono combinazioni, distinguere assenza di successi, dati
   insufficienti e ricerca limitata. Restituire modalità, combinazioni esaminate
   e troncamento anche nel contratto worker.

La complessità è O(K × N × L) nella forma diretta, migliorabile riusando somme
dei sottoinsiemi. Misurare prima di ottimizzare; suddividere il lavoro in blocchi
per non monopolizzare il worker. I limiti 12/5.000/20 sono parametri tecnici
iniziali da verificare su fixture, non criteri di plausibilità politica.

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
- assenza certificata in un ramo, rinnovo singolo, archivio con affiliazioni
  incomplete, ID invalidi e accesso a risultati di altro proprietario;
- ricerca esaustiva su un piccolo esempio verificabile indipendentemente,
  ricerca limitata dichiarata, ordinamento stabile e identità dei risultati
  fra suggerimento e selezione manuale;
- UI con tastiera, larghezza 360 px, riapertura, reset su cambio sessione e
  assenza di richieste per suggerimenti non ancora aperti.

Comandi previsti, da `web/`, dopo l'implementazione:

```powershell
npm run check
npm test -- src/lib/politics/majority.test.ts src/lib/politics/stored-majorities.test.ts
npm run test:e2e -- majority-composer.spec.ts
```

Usare fixture sintetiche e campagne compatte, includendo una verifica delle
risorse con 1.000 simulazioni senza nuovo fitting. Eventuali campagne lunghe o
acceptance complete saranno lanciate da Luca; non sono necessarie per redigere
questo piano. Nessun test eseguito durante la pianificazione.
