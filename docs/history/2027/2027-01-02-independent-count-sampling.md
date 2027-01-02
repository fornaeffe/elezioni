# Uniformi indipendenti e conteggi esatti: proposta 1

Implementata la [prima proposta VE-06](../../politics-vote-effect-optimizations.md#priorità-1--uniformi-dirette-e-campionamento-dei-conteggi),
inclusa la valutazione del campionatore binomiale alternativo. Luca autorizza
nuove realizzazioni a seed uguale, conservando il modello teorico e le norme.
Le identità di legge e dei modelli M01 2.0.0 / M02 3.0.0 restano invariate.

## Decisioni e integrazione

- `independentForecastRandom` separa gli stream indipendenti dalla copula.
  M02 lo usa soltanto per i conteggi delle celle fisiche, con indirizzo
  seed/ID globale/ramo/cella. Le uniformi aperte di `fitRandom` non passano
  più attraverso normale/CDF. Lo stream del Senato non valuta una normale
  comune inutilizzata. Il factory con copula conserva esattamente i draw
  precedenti, anche con correlazioni nulle, negative o estreme.
- La binomiale condivisa sostituisce la ricorsione Gamma/Beta con BTPE per
  $n\min(p,1-p)>30$, usando il rapporto delle masse binomiali per rejection.
  Vicino al modo il rapporto usa una breve ricorrenza; altrove `log1p` e resti
  di Stirling evitano la sottrazione di grandi log-fattoriali. Nessuna cache
  globale trattiene coppie $(n,p)$ delle simulazioni.
- Nel regime sparso si conserva l'inversione esatta dei tempi geometrici,
  usando `log1p` per entrambi gli argomenti ed estendendola fino a media 30.
  È stata valutata anche l'inversione sottrattiva della CDF binomiale, come
  nel [riferimento NumPy 2.4.0](https://github.com/numpy/numpy/blob/v2.4.0/numpy/random/src/distributions/distributions.c).
  Una griglia mirata ha rilevato esaurimento della massa cumulata con uniformi
  vicine a uno, anche per $n=10.000,p=0,0001$. L'inversione dei tempi evita
  questo problema senza un limite di coda, restart o correzioni dei conteggi.
  La versione sottrattiva sperimentale non è nel runtime finale.
- La multinomiale resta una sequenza delle stesse binomiali condizionate.
  Non cambiano probabilità fisiche, aggregazione nelle liste, supporti nulli,
  elettorati, copula del campo, passi temporali, norme o fallback legali.
  Lo stesso campionatore serve anche le preferenze: cambiano le realizzazioni,
  non la legge multinomiale delle combinazioni valide.
- La trace M02 dichiara stream copula, stream indipendente e versione del
  campionatore. La generazione fisica diventa `fast-share-physical-cells-v2`;
  le chiavi M02 includono sampler/stream e la provenienza delle preferenze
  dichiara il sampler. Nessuna modifica allo schema dello scenario o al seed
  dei sorteggi legali. I digest transitivi esistenti di build/checkpoint/sessioni
  distinguono le nuove esecuzioni e impediscono una ripresa con un altro build.

## Verifiche mirate

Evidenze locali complete in `data/derived/count-sampling-proposal-1-final/`.
L'agente ha eseguito soltanto verifiche mirate. La successiva campagna lunga
di risorse è stata eseguita da Luca e revisionata nella sezione seguente.

- Nuovi test: CDF contro convoluzione indipendente di Bernoulli; momenti a
  cavallo dei regimi, probabilità rare/riflesse e grandi conteggi; covarianze
  multinomiali negative, totali interi e zeri; uniformi estreme e code senza
  troncamento; isolamento degli indirizzi e delle lane; uniformità e assenza
  di correlazione fra gli stream indipendenti delle Camere.
- La copula è confrontata draw per draw con la sua costruzione precedente
  per correlazioni $\rho\in\{-1,-0.8,0,0.8,1\}$. Un test d'integrazione impedisce l'uso
  della copula o di normali nei conteggi M02. Il controllo della stima centrale
  intercetta entrambi i factory per provare che non consuma estrazioni.
- Il gruppo iniziale di nove file ha 114 test passati e due attese obsolete
  sugli esiti dei vecchi seed (`unit.json`). I nuovi conteggi completano
  l'ID 1 della fixture fisica e l'ID 7 della fixture comune M02, che prima
  incontravano `initial-overallocation`. Aggiornate ad aspettative esatte
  di completamento, senza cambiare ID, cercare sostituti o accettare entrambi
  gli esiti. I test normativi su conteggi forniti restano invariati.
  I due file corretti passano tutti i 42 test (`unit-seed-expectations.json`);
  il test centrale esteso passa tutti i cinque casi (`unit-central-streams.json`).
  Nel complesso i 116 test distinti dei nove file risultano verificati.
- `npm run check`: zero errori e zero avvisi. `npm run check:data`: passato.
  Output completi nei rispettivi log, senza modifiche a fixture congelate,
  checksum o snapshot di produzione.

Il replay nazionale mirato, conservato in
`data/derived/count-sampling-proposal-1-replay/profile.summary.json`, completa
l'ID 1 dello scenario della baseline con $N=1.000$ invariato, h fisso 1.000 e
tutte le 17 alternative. Preparazione 38,946 s, generazione voti 1,269 s,
assemblaggio 0,768 s, scrutinio base 0,428 s; perturbazioni cumulate 1,863 s
e scrutini alternativi cumulati 5,909 s. Sono tempi Node con Inspector,
allocazioni campionate, GC e impronte; non una misura del browser o un confronto
causale con i vecchi profili. Il profiler certifica il completamento delle
chiamate e conserva le impronte; non è il gate di accettazione legale. CPU e
heap completi restano nella directory del replay, il log in `replay.log` nella
directory delle verifiche. La nuova implementazione è identificata dal digest
`implementation-v1-bf28a2eef81c2bdc825651b3cb2a606b18582d2d6a59d01c01a20e7aff084aef`.

## Confronto numerico

Il nuovo `web/scripts/acceptance/count-sampling-profile.ts` confronta separatamente
le uniformi e il campionatore. La vecchia ricorsione è una fixture di test,
copiata dal commit `30581236d7923fdcc6890b0cfe321963bc3700a0`, senza un percorso
alternativo nel runtime. Il riepilogo è `profile.summary.json`; i log completi
sono in `benchmark.log`. Node 24.24.0, due warmup, nove ripetizioni, 600
multinomiali a 18 categorie per ogni taglia, ordine dei tre metodi ruotato.
Conservazione dei totali e checksum deterministici controllati nel confronto.

| Elettori | Copula + ricorsione | Dirette + ricorsione | Dirette + inversione/BTPE |
| ---: | ---: | ---: | ---: |
| 100 | 14,743 ms | 4,502 ms | 4,092 ms |
| 10.000 | 45,786 ms | 13,165 ms | 3,291 ms |
| 1.000.000 | 102,207 ms | 30,846 ms | 3,208 ms |

Le sole uniformi dirette guadagnano circa 3,3–3,5×; il nuovo campionatore
aggiunge circa 1,1–9,6×. Totale circa 3,6–31,9× **nel kernel sintetico**.
La binomiale sparsa $n=10.000,p=0,001$ non mostra un ulteriore vantaggio:
1,946 contro 1,957 ms, includendo il factory. Il benchmark conserva anche
le misure binomiali nei due lati della soglia di media 30.

Non sono misure di generatore completo, browser, pool, RAM o durata della
campagna nazionale. I test e l'equivalenza della decomposizione verificano il
modello del campionamento; non sostituiscono una campagna statistica sugli
esiti elettorali finali. Le vecchie impronte dei conteggi e gli esiti legali
di specifici ID non sono più criteri di parità fra implementazioni.

Da `web/`, il confronto breve si ripete con:

```powershell
node --import tsx scripts/acceptance/count-sampling-profile.ts
```

## Campagna nazionale eseguita da Luca

Luca ha comunicato il superamento della campagna
`data/derived/vote-effect-resources/baseline-2027-01-02T10-24-47-829Z-8020/`:
uno passato, zero altri esiti, 4.605,4 s riferiti dal runner. L'agente ha
iniziato da `campaign.summary.json`, poi ha verificato ricevuta, risultato,
membership delle evidenze e campioni di memoria. Nessuna nuova campagna o
simulazione è stata lanciata durante questa revisione.

Gli script ripetibili `review.mjs`, `compare.mjs` e `details.mjs`, i log e
`review.summary.json` / `comparison.summary.json` sono conservati in
`data/derived/count-sampling-campaign-review-2027-01-02/`. I report originali
restano intatti. Il confronto usa la
[campagna post-VE-06 precedente](2027-01-02-vote-effect-performance-review.md).

- Scenario JSON identico: riforma/M02, intervento congiunto su Emilia-Romagna
  P01, N=1.000, 17 alternative, quattro worker per fase. h automatico resta
  1.000. Stessi Node 24.24.0, Chrome 159.0.8154.113 e hint del browser.
- Revisione Git `30581236d7923fdcc6890b0cfe321963bc3700a0` con le modifiche della
  proposta 1 nel working tree, elencate nella ricevuta. Il digest dell'esecuzione
  ordinaria coincide con quello del replay mirato riportato sopra.
- Playwright: uno passato, zero skip/retry, nessun errore del runner o pagina.
  Membership 1–1.000 in entrambe le fasi, coincidente con la ricevuta. Mille
  scrutini base e mille per ciascuna alternativa, **18.000 scrutini** totali.
  Tutte le celle conservano mille coppie esatte, nessun esito ignoto.
- Zero gruppi di errori, 19.000 gruppi con avvisi. I codici legali e la loro
  membership restano nelle evidenze; gli avvisi non sono stati nascosti o
  riclassificati. Questo controllo non sostituisce il gate legale finale VE-08.

| Voce | Prima della proposta 1 | Dopo |
| --- | ---: | ---: |
| Tempo test del runner | 5.756,9 s | 4.605,4 s |
| Tempo nel riepilogo campagna | 5.753,0 s | 4.601,5 s |
| Preparazione | 50,3 s | 51,0 s |
| Pool pianificazione | 22m33,8s | 12m15,0s |
| Pool analisi | 1h12m18,6s | 1h03m24,0s |
| Commit IndexedDB, sottofase | 4,24 s | 4,68 s |
| Picco privato campionato Chrome | 4,72 GiB | 4,45 GiB |
| RAM libera minima campionata | 2,29 GiB | 3,49 GiB |

Il totale osservato si riduce di **20,0%**, circa **19m12s**. La pianificazione
scende del 45,7%, l'analisi del 12,3%. Il picco privato diminuisce del 5,7%,
ma le mediane private nei quattro quarti dell'analisi sono ancora circa
3,79/3,83/3,78/3,76 GiB. La RAM libera dipende anche dagli altri processi.
Restano quattro worker e il precedente OOM con otto non viene ripetuto.

| Lavoro cumulato dei worker | Prima, secondi | Dopo, secondi | Quota dopo |
| --- | ---: | ---: | ---: |
| Generazione voti, due passaggi | 9.310,0 | 4.412,3 | 24,85% |
| Assemblaggio | 1.622,6 | 1.604,0 | 9,04% |
| Perturbazione e validazione | 2.347,9 | 2.427,4 | 13,67% |
| Scrutinio base/alternative | 8.997,7 | 9.231,5 | 52,00% |
| Proiezioni e residuo | 76,3 | 77,5 | 0,44% |

La generazione si riduce del **52,6%**; lo scrutinio e le perturbazioni sono
rispettivamente circa +2,6% e +3,4%. Le durate includono GC e descheduling e si
sovrappongono fra worker. Nuovi conteggi e preferenze possono cambiare anche i
percorsi legali. Non è un confronto randomizzato né una separazione del
contributo delle uniformi da quello della binomiale.

Gli aggregati non coincidono più, come consentito dal cambio di stream:
601 delle 2.125 celle alternativa/ambito/destinatario cambiano almeno una
misura; la differenza massima osservata è nove eventi su mille (0,9 punti
percentuali) e 0,029 nella media del delta seggi. È un confronto descrittivo,
non una prova statistica di equivalenza della distribuzione degli esiti finali.
Restano le verifiche numeriche del campionatore e l'invarianza della sua legge.

Il secondo passaggio di generazione pesa ora 2.307,0 s, il **13,00%** del
lavoro cumulato: questo aggiorna il budget lordo della proposta 2 rispetto al
precedente 21,25%. Scrutinio e perturbazione restano i successivi grandi ambiti
di intervento; nessuna ulteriore ottimizzazione è stata applicata nella revisione.
