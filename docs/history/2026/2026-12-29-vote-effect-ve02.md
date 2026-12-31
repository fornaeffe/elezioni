# VE-02: perturbazioni legali e misure dell'effetto del voto

Implementata la seconda fase del [piano](../../tasks/politics-vote-effect.md).
La [voce TODO](../../../TODO.md) resta aperta a partire da VE-03. Le nuove
funzioni pure operano sugli input legali già assemblati e sugli esiti dei due
scrutini esistenti, senza introdurre nuove regole di scrutinio o cambiare il
modello statistico.

## Perturbazioni e confini

Il registry associa riforma e Rosatellum agli adattatori di conteggi fisici,
perturbazione, dotazioni e ledger personale finale. Il wrapper verifica legge,
ID, rinnovo, geografia disponibile e alternativa votabile; distribuisce lo
stesso incremento in ogni ramo selezionato e riparte sempre dall'input base.
Lo zero è ammesso soltanto come verifica interna di identità; gli incrementi
pubblici restano potenze di 10 con esponente intero non negativo. Gli input prodotti sono indipendenti
dalla base e le preferenze non vengono rigenerate.

Nella riforma cambiano voti diretti, totale del candidato collegato alle schede
speciali, vista TAA e combinazioni vuote dei certificati di preferenza. Margini
dei candidati, affiliazioni, candidature, altri voti e componenti al solo
soggetto/candidato restano invariati. Missing/adjudicated conservano la loro
rappresentazione. Gli override supplied della vista TAA conservano i propri
scostamenti: si aggiungono solo le nuove schede fisiche. Il risultato passa il
validatore legale esistente. I componenti rimasti invariati possono essere
riattribuiti diversamente dalle regole ordinarie, come verificato con un caso
di redistribuzione dei voti al solo soggetto fra due liste coalizzate.

Nel Rosatellum aumentano insieme la lista e il suo candidato locale; la
differenza dei voti al solo candidato è preservata. Il denominatore fisico usa
i totali candidati più le schede senza candidato di Altre liste. L'elettorato
va fornito dalla generazione esatta perché lo scrutinio non lo contiene.
Nessun contesto RNG consumato è conservato o condiviso fra le due esecuzioni;
rimangono gli stream sequenziali ordinari, con gli spostamenti di sorteggio
ammessi da Luca.

## Eletti, copertura e punteggio

Le proiezioni usano gli indirizzi finali dopo plurielezioni/recuperi e
`finalAffiliations`. I seggi di premio senza collegio finale restano nazionali;
quelli recuperati in una lista ordinaria contano nel collegio finale. Il locale
riforma segue il contratto delle serie esistenti; nel plurinominale Rosatellum
contano anche gli uninominali contenuti nel suo insieme di schede fisiche.

Il Rosatellum conta gli `ELETTO` personali, non le quote `ELETTI` delle liste o
`ELETTO_QUI_O_ALTROVE`. Le sue unità sono quelle disgiunte del compositore:
liste, uninominali autonomi nella lista e uninominali di coalizione nel
soggetto sostenitore. Nessuna quota proporzionale di questi ultimi viene
assegnata alle liste. Altre liste non produce eletti; la riforma conserva il
bucket senza affiliazione dichiarata.

Il layout registra unità/ambiti/dotazioni, e gli esiti diventano intervalli di
eletti possibili. Un seggio esaurito è noto vacante; uno irrisolto o un esito
mancante non è una sconfitta. Il totale dei rami si forma nella stessa
simulazione prima di valutarne il segno, così un +1/-1 si compensa. I lotti
aggregati committano tutte le alternative di un ID insieme e respingono
duplicati o dati incompatibili prima di mutare gli accumulatori.

Calcolate soltanto probabilità di guadagno/perdita e media, con conteggi e
copertura. N richiesto resta il denominatore anche dopo interruzioni o
fallimenti. Medie e probabilità mantengono limiti conservativi; quattro o cinque
eventi restano risultati utilizzabili. Effetto medio per voto e score nazionale
usano h, senza dividerlo fra i due rami; i pesi negativi invertono correttamente
gli estremi. La funzione dei punteggi non trasforma intervalli sovrapposti in
una graduatoria certificata e non elimina gli zeri o i risultati poco frequenti.

## Helper condivisi e verifica

Estratti `reform-2026/ballot-counts.ts`, `ballot-identity.ts` e `seat-units.ts`
per dare un solo proprietario alle viste TAA, alle identità delle candidature
Rosatellum e alle unità disgiunte. Riutilizzati rispettivamente nell'assemblaggio,
nella presentazione ordinaria e nel compositore. I tipi modificabili delle
unità del compositore conservano il contratto precedente; il layout dell'analisi
rimane immutabile. Nessuna modifica a scenari, archivi, defaults o JSON generati.

Da `web/`:

```powershell
npm test -- src/lib/politics/vote-effect src/lib/politics/majority.test.ts src/lib/politics/majority-search.test.ts src/lib/politics/stored-majorities.test.ts src/lib/politics/result-presentation.test.ts scripts/data-preparation/generation-boundaries.test.ts --reporter=default --reporter=json --outputFile=../data/derived/vote-effect-ve02/unit.json
npm test -- src/lib/politics/execution/execution.test.ts -t "executes reform"
npm run check
```

Suite principale: **125 test passati, zero falliti e zero saltati**, in undici
file (77 del dominio effetto voto e 48 dei contratti condivisi). Evidenze locali:
[unit.json](../../../data/derived/vote-effect-ve02/unit.json) e
[stdout/stderr](../../../data/derived/vote-effect-ve02/unit.log).
I due controlli mirati di parità dell'esecuzione ordinaria M01/M02 sono passati;
i restanti 25 casi di quel file erano esclusi dal filtro `-t`, non nuovi skip
di accettazione o fallimenti legali ignorati. `npm run check` concluso con zero
errori e zero avvisi, con [log completo](../../../data/derived/vote-effect-ve02/check.log).
Verificati anche riferimenti documentali e `git diff --check`.

I test includono due singole simulazioni dai percorsi comuni reali, riforma/M01
e Rosatellum/M01, confrontando base e controfattuale e lo zero di identità.
Le fixture legali controllate verificano certificati con/senza combinazione
vuota, componenti, TAA, soli voti al candidato, affiliazioni miste, premio,
recupero dopo indisponibilità e differenza fra irrisolto e vacante. Un aumento
alla sola Camera rimuove il premio congiunto e cambia anche i seggi al Senato.
Le fixture numeriche verificano tre misure, compensazione fra rami, intervalli,
pesi negativi, atomicità e risultati con quattro/cinque eventi su mille.

## Limiti

VE-02 non avvia fitting, generazione, scrutini o worker nel prodotto: fornisce
funzioni pure da collegare nel driver VE-03. La produzione dei lotti per ID,
diagnostica operativa persistente, annullamento/ripresa, checkpoint e pagina
restano nelle fasi successive. Il limite dell'incremento sull'intera serie
resta responsabilità del planner VE-01; l'adattatore applica il valore già
pianificato e verifica la capacità fisica del singolo input tramite il wrapper.

Nessuna campagna lunga, ricerca di seed sostitutivi o rigenerazione dati.
Il test di mille ID usa delta sintetici, non mille elezioni nazionali. Le due
simulazioni integrate e le fixture ridotte non dimostrano durata o memoria di
una campagna completa: tali misure restano VE-05, da lanciare con Luca.
