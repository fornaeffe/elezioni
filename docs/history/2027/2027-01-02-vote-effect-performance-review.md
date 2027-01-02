# Campagna post-VE-06: confronto e proposte prestazionali

Luca ha eseguito la campagna
`data/derived/vote-effect-resources/baseline-2027-01-01T21-39-28-430Z-452/` e
ha chiesto altre proposte: modello teorico e norme/interpretazioni invariati,
riproducibilità a seed/versione fissati, senza obbligo di conservare i vecchi
numeri estratti. **Nessuna nuova ottimizzazione runtime è stata implementata
in questa revisione.** Le [proposte ordinate](../../politics-vote-effect-optimizations.md#proposte-successive)
aggiornano la ricerca VE-06.

## Verifica e confronto della campagna

Lettura iniziata da `campaign.summary.json`, poi ricevuta, risultato esportato,
evidenze e campioni selezionati. Analisi derivata e script ripetibili in
`data/derived/vote-effect-review-2027-01-02/`: `review.summary.json`,
`comparison.summary.json`, `review.mjs`, `compare.mjs`. Gli artefatti originali
sono rimasti intatti. Confronto con la
[baseline precedente](2027-01-01-vote-effect-baseline-review.md).

- Commit `fcc91fa5e1c19e8abb5b60ef8b12b822c7800793`, working tree pulito al lancio.
  Stesse versioni Node 24.24.0 e Chrome 159.0.8154.113 della prima baseline.
- Scenario JSON identico: riforma/M02, intervento congiunto su Emilia-Romagna
  P01, N=1.000, h=1.000, 17 alternative, quattro worker per fase.
- Report Playwright: uno passato, zero skip/retry, nessun errore registrato.
  Membership 1–1.000 in entrambe le fasi, coincidente con la ricevuta.
  18.000 scrutini: mille base e mille per ciascuna alternativa.
- Tutte le celle hanno mille coppie esatte, nessun esito ignoto. Gli aggregati
  esportati, associati per ambito e destinatario, coincidono con quelli della
  baseline. Questo confronto non prova l'identità di ogni input/esito per ID.
- Zero gruppi di errori, 19.000 gruppi di avvisi, mantenuti nelle evidenze.
  La misura delle risorse non sostituisce il gate legale finale.

| Voce | Prima | Dopo VE-06 |
| --- | ---: | ---: |
| Tempo test riferito dal runner | 7.980,7 s | 5.756,9 s |
| Tempo misurato nel riepilogo della campagna | 7.979,2 s | 5.753,0 s |
| Preparazione | 50,3 s | 50,3 s |
| Pool pianificazione | 22m06,8s | 22m33,8s |
| Pool analisi | 1h49m50,2s | 1h12m18,6s |
| Commit IndexedDB, sottofase | 4,75 s | 4,24 s |
| Picco campionato privato Chrome | 4,87 GiB | 4,72 GiB |

Il totale osservato si riduce di **27,9%**, circa 37 minuti; la pianificazione
resta sostanzialmente invariata. Sono campagne successive sulla stessa macchina,
non un esperimento randomizzato che isoli il contributo di ogni modifica.

| Lavoro cumulato nei worker | Prima, secondi | Dopo, secondi | Quota dopo |
| --- | ---: | ---: | ---: |
| Generazione voti, due passaggi | 9.470,5 | 9.310,0 | 41,65% |
| Assemblaggio | 1.517,6 | 1.622,6 | 7,26% |
| Perturbazione e validazione | 4.001,0 | 2.347,9 | 10,50% |
| Scrutinio base/alternative | 16.043,2 | 8.997,7 | 40,25% |
| Proiezioni e residuo | 93,6 | 76,3 | 0,34% |

Le somme sono lavoro locale sovrapposto, includono GC/descheduling e non vanno
sommate ai tempi trascorsi dei pool. Scrutinio e perturbazione diminuiscono
rispettivamente di circa 43,9% e 41,3%; la generazione cambia soltanto di circa
−1,7%. Le mediane per alternativa sono circa 488–512 ms per scrutinio e
130–139 ms per perturbazione; non emerge una singola lista anomala.

La nuova memoria privata mediana nei quarti dell'analisi è circa
3,77/3,79/3,72/3,77 GiB. La RAM libera minima campionata è **2,29 GiB**;
non è prova di margine sufficiente per aumentare il pool. Restano quattro worker
e il precedente OOM con otto non viene ripetuto.

## Ricerca mirata e nuove priorità

Il codice conferma altri costi evitabili:

1. I conteggi multinomiali, dichiarati indipendenti fra schede/Camere, consumano
   uniformi ottenute tramite normale e CDF normale. I contesti con copula devono
   restare distinti; quelli indipendenti possono usare uniformi dirette.
2. Il secondo passaggio rigenera voti già prodotti: nella campagna vale 4.750,1 s,
   il **21,25%** del lavoro dei worker. Su 86 collegi fisici e 24 liste, mille
   matrici dense a otto byte per conteggio valgono circa **15,75 MiB**, esclusi
   trace, elettorati, viste derivate e overhead. Una cache numerica su disco,
   con RAM limitata e contratto verificato, è diversa da mille input legali in RAM.
3. I controfattuali validano ancora shape e voti/preferenze di tutto l'input.
   Un costruttore interno certificato può controllare il delta e le dipendenze
   effettivamente modificate mantenendo il confine pubblico completo.
4. Lo scrutinio composto materializza/clona tutte le comunicazioni, poi
   l'analisi le proietta su pochi dati. Separare esecuzione legale e raccolta
   dei risultati, conservando tutti i controlli, fallback, sorteggi e avvisi.
5. Compilare il piano numerico M02 con indici/workspace e indirizzi stabili;
   valutare poi Wasm per kernel batch, includendo costo dei buffer e determinismo.
6. Valutare infine un motore legale con dipendenze e riuso incrementale espliciti.
   Non presumere località degli effetti: soglie/premio congiunto/riparti e
   percentuali dei candidati possono propagare il cambiamento.

Le prime quattro proposte precedono ulteriori worker o un port completo.
Il fitting (~50 s) e lo storage (~4 s nei commit) non sono i colli di bottiglia.

## Prototipo numerico limitato

`counts-prototype.mts` e `counts-prototype.summary.json`, nella directory di
revisione, confrontano l'attuale multinomiale con lo stesso campionatore
binomiale alimentato da uniformi dirette indipendenti. Nessuna esecuzione del
modello nazionale, fitting o scrutinio; nessuna modifica al codice applicativo.

Cinque round, ordine alternato, 600 schede sintetiche per variante/round,
18 categorie, elettorati 500/3.000/50.000. Node 24.24.0 su Windows x64.
Mediane **47,88 ms** contro **12,96 ms**, rapporto **3,70× nel solo kernel**.
Verificati interi non negativi, conservazione e ripetibilità. Non sono stati
validati in questo prototipo momenti/code/correlazioni o il modello completo.
Il rapporto non si applica al 41,65% della generazione né al totale della campagna.

## Vincoli e verifiche richieste

Cambiare campionatore/stream richiede nuove versioni, test delle distribuzioni,
dipendenze, code, zeri strutturali e invarianti, oltre a ripetibilità rispetto
a worker/chunking/ripresa. I vecchi vettori estratti non sono più un vincolo
assoluto. Il modello non può essere accelerato cambiando passo del campo,
ignorando piccole liste o adottando approssimazioni distributive non approvate.

La legge resta verificata sul medesimo input concreto: conservare interpretazioni,
sorteggi legali, diagnostica e partial/unknown. La riproducibilità del workflow
comprende anche la costruzione degli input e l'accoppiamento base/controfattuali.
Non mescolare aggregati di implementazioni diverse e non modificare il binding
di vecchie sessioni per farle riprendere.

Non sono state eseguite altre campagne lunghe o rerun di fallimenti legali
approvati. Prossimo passo proposto: separare i costi nel worker browser su pochi
ID, quindi implementare e misurare i primi quattro interventi separatamente.
TODO e piano aggiornati; VE-07 e VE-08 restano aperti.
