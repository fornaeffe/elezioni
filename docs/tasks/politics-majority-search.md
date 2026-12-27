# Ricerca progressiva delle maggioranze minime

Contratto attuale dei suggerimenti, sostitutivo del criterio per cardinalità e
medie del compositore iniziale. Per unità disgiunte, dotazioni legali, selezione
manuale e coperture vedere il [contratto del compositore](politics-majority-composer.md).

## Criterio e copertura

Per un rinnovo congiunto usare la probabilità empirica della maggioranza
contemporanea Camera–Senato nella stessa simulazione; altrimenti il ramo
rinnovato. Il denominatore resta il numero di simulazioni richieste $N$.
Non filtrare tramite seggi medi né dedurre affinità da colori, ordine,
correlazioni elettorali o nomi. Le medie servono solo a scegliere l’ordine
deterministico di esplorazione.

Con il filtro di una singola simulazione, applicare questi criteri al solo
campione selezionato con livello interno 1: maggioranza certa e perdita della
maggioranza in ogni rimozione ammessa. Nascondere livelli e probabilità nella UI,
usare gli esiti sì/no/non determinabile e i conteggi della simulazione anche
per ordinare l’esplorazione. Denominatori, lettura puntuale e ciclo di vita sono
descritti nel [contratto della vista singola](politics-majority-composer.md#singola-simulazione-nel-parlamento).

I livelli predefiniti sono 50%, 80%, 95%. L’utente può modificarli con percentuali
maggiori di zero e fino a 100, separate da `;` (virgola decimale ammessa).
Duplicati eliminati, livelli ordinati. Nessun tetto al numero di proposte.

Per ogni selezione $S$, siano $W(S)$ i successi certi, $L(S)$ gli insuccessi
certi e $U(S)$ gli esiti sconosciuti. I limiti sono:

$$p^-(S)=W(S)/N,\qquad p^+(S)=(N-L(S))/N.$$

La ricerca mantiene di default intere le coalizioni negli accordi con altri
soggetti. Sono ammessi sottoinsiemi interni a una sola coalizione, oppure
unioni di coalizioni complete e unità autonome. Il checkbox «Mantieni intere
le coalizioni negli accordi con altri soggetti» disattiva questo vincolo.
Il criterio è applicato durante la generazione, non come filtro delle finaliste.

La minimalità è relativa agli insiemi ammessi dal vincolo scelto. Sia
$\mathcal R(S)$ l’insieme delle rimozioni che producono i sottoinsiemi propri
ammissibili massimali. Un nucleo è certificato minimo al livello $q$ quando:

$$p^-(S)\ge q\quad\text{e}\quad
p^+(S\setminus G)<q\quad\text{per ogni }G\in\mathcal R(S).$$

Non basta che il limite inferiore di una riduzione sia sotto il livello.
Negli accordi misti vincolati, ogni rimozione riguarda una coalizione intera
oppure una unità autonoma; dentro una sola coalizione e nella ricerca libera
si rimuovono le singole unità. Ogni sottoinsieme proprio ammissibile è contenuto
in uno dei sottoinsiemi massimali verificati: la monotonia rende sufficiente
questo controllo. Se una riduzione lascia una sola coalizione, le successive
riduzioni tornano a riguardare i suoi singoli membri. Un accordo completo può
essere minimo nei vincoli anche quando una sua ricomposizione parziale vincente
sarebbe ammessa solo nella ricerca libera.
Ogni proposta contiene tutti i livelli per cui è certificata, gli aggregati
esatti/conservativi del compositore e le probabilità senza ciascuna componente
rimovibile (`removals`, con uno o più ID di unità).
Il guadagno di un’estensione e il calo alla rimozione sono intervalli quando
gli esiti sono incompleti; non sottrarre semplicemente due limiti inferiori.

Disattivando il vincolo sono ammesse tutte le combinazioni delle unità disgiunte,
anche coalizioni parziali miste. Le unità senza affiliazione restano autonome.
Gli uninominali Rosatellum di coalizione
restano una unità separata; quelli di lista autonoma sono parte della lista.
Le coalizioni utilizzate in parte vengono indicate confrontando tutte le unità
del catalogo, comprese quelle con zero seggi. Unità certamente sempre a zero
possono essere escluse dall’esplorazione atomica; restano incluse nei blocchi
di coalizione completa, la cui integrità è strutturale e non dipende dai seggi.
Uno zero incerto non autorizza questa esclusione.

## Esplorazione e aggiornamenti

`majority-search.ts` è il nucleo TypeScript puro. Usa conteggi e indicatori di
assenza per unità, ramo e ID di simulazione, caricati da `stored-majorities.ts`.
Ogni ricetta di unità è letta una volta per ricerca, non per combinazione.
La matrice resta nel worker: memoria dei seggi O(unità × simulazioni × rami).
La selezione manuale conserva l’accumulo per unità con memoria O(simulazioni).
Non cambiano archivi, database o fingerprint persistenti.

La ricerca prova prima singole unità, coalizioni intere, coppie di soggetti
dello scenario e l’unione totale, riducendole a nuclei quando possibile.
Segue l’esplorazione completa degli insiemi ammissibili per ogni livello:
domini interni alle coalizioni e dominio dei blocchi completi nel caso
predefinito; tutte le unità atomiche quando il vincolo è disattivato.
Si potano i rami che contengono già un nucleo certificato, che raggiungono già
il livello (i loro soprainsiemi non possono essere minimi), o il cui insieme
massimo residuo non può raggiungerlo nemmeno nel limite superiore.
Nessun limite euristico è presentato come ricerca completa.

Gli esiti per simulazione e le mediane condividono il contratto di
`majority.ts`; le valutazioni intermedie evitano l’ordinamento delle mediane.
Non si conserva una cache esponenziale delle valutazioni. Il costo nel caso
peggiore e il numero di nuclei rimangono esponenziali.

Il protocollo `result-service-majorities`, distinto dall’avanzamento degli
archivi, invia fase, conteggio delle valutazioni e sole nuove proposte già
certificate. Prima proposta subito; aggiornamenti successivi raggruppati,
con flush finale anche dopo interruzione. I checkpoint cooperativi consentono
al worker di ricevere richieste di interruzione. La risposta terminale contiene
l’insieme completo dei risultati trovati e `complete` oppure `interrupted`.
Un errore operativo resta un errore e non viene trasformato in interruzione.

Le valutazioni contano anche riduzioni e limiti ottimistici; non rappresentano
il numero di insiemi distinti. Non mostrare percentuali di completamento o una
graduatoria globale. `complete` con dati mancanti significa esplorazione finita
dei nuclei certificabili: rimane esplicita la possibile esistenza di alternative
non certificabili. La latenza iniziale include lettura e indicizzazione dei dati.

## Famiglie e ciclo di vita

`majorityFamilies` identifica come radici le proposte che non contengono altre
proposte trovate. Raggruppa prima per cardinalità, confrontando solo le radici
di cardinalità minore mediante maschere BigInt; evita i confronti fra nuclei
di pari dimensione e conserva l’ordine di scoperta. Il caso peggiore e il numero
di relazioni rimangono quadratici. Le estensioni compaiono nei dettagli della prima radice che
contengono, in ordine di scoperta; le altre radici hanno collegamenti alla
stessa scheda, senza duplicarla. Nuovi sottoinsiemi possono riorganizzare la
famiglia; non eliminano la validità dei nuclei già verificati. Alternative
non incluse l’una nell’altra restano distinte.

`PoliticsMajoritySuggestions.svelte` possiede configurazione, lavoro e stato
della ricerca; `PoliticsMajorityFamily.svelte` possiede l’apertura dei rinforzi;
`PoliticsMajorityProposal.svelte` possiede la scheda e i dettagli. Famiglie e
rinforzi si visualizzano a gruppi di dieci, senza limitare i risultati della
ricerca. Le schede dei rinforzi, i collegamenti condivisi e i ruoli dei membri
si montano solo all’apertura dei rispettivi dettagli; anche i collegamenti
condivisi si visualizzano a gruppi di dieci. Le proposte immutabili sono
conservate in una `SvelteMap`, senza proxy profondi sui risultati. La risposta
terminale aggiunge solo le proposte non già ricevute, preservandone l’identità.
I collegamenti condivisi portano al nucleo proprietario, dove aprire i rinforzi.
Gli aggiornamenti e le risposte terminali sono vincolati al lavoro originale.
Una nuova ricerca o distruzione invalida i callback precedenti e interrompe
il lavoro sul client e sulla sessione catturati all’avvio. Una ricerca terminata
non richiede una nuova cancellazione alla distruzione. L’interruzione esplicita
mantiene le schede; anche un errore tardivo conserva le proposte certificate.
Nessun effetto reattivo muta stato e nessuna nuova persistenza viene introdotta.

## Verifica mirata

Da `web/`:

```powershell
npm run check
npx vitest run src/lib/politics/majority.test.ts src/lib/politics/majority-search.test.ts src/lib/politics/stored-majorities.test.ts src/lib/politics/parliament.test.ts src/lib/core/result-service-client.test.ts
npx playwright test --config playwright.majority.config.ts
```

L’oracolo indipendente enumera tutti i sottoinsiemi di piccoli casi sintetici.
Le fixture browser coprono progressione, interruzione, errore tardivo, famiglie,
configurazione, cambio sessione e dati persistiti per entrambe le leggi.
Queste prove non equivalgono a una campagna di accettazione o a misure su archivi
reali di grandi dimensioni; le campagne lunghe restano a lancio di Luca.
