# VE-05 — Revisione della baseline nazionale riforma/M02

Luca ha eseguito la campagna
`data/derived/vote-effect-resources/baseline-2026-12-31T23-55-21-200Z-9352/`.
Revisione iniziata da `campaign.summary.json`, poi ricevuta, timeline,
evidenze JSONL e statistiche selezionate del risultato. Gli artefatti originali
sono rimasti intatti. Analisi derivata e script di lettura locale in
`data/derived/vote-effect-review-2027-01-01/review.summary.json` e `review.mjs`.

## Esito e perimetro

- Commit del codice: `18aa8b52882b983e116a67b024410d540d4b00d6`, working tree
  pulito al lancio. Node 24.24.0, Chrome headless 159.0.8154.113 su Windows.
- Scenario default riforma/M02, entrambi i rami, Emilia-Romagna P01 alla Camera
  e al Senato. **1.000 ID**, **17 alternative**, **quattro worker** in entrambe
  le fasi e **h automatico = 1.000**, uguale al valore riferito nella prova manuale.
- Test Playwright: uno passato al primo tentativo, zero skip/retry, nessun
  errore del runner. Verificato con il validatore comune di accettazione browser.
- Le evidenze contengono i prefissi esatti 1–1.000 per pianificazione e analisi,
  senza buchi o duplicati; coincidono con la membership nella ricevuta.
  Tutte le celle delle 17 alternative hanno 1.000 coppie esatte ed esiti ignoti
  pari a zero. Nessun gruppo di errori o errore della pagina registrato.
- Eseguite **17.000 chiamate controfattuali**, mille per lista, più mille base.
  Non è stata avviata una seconda esecuzione ordinaria o un'altra campagna.

Questo è un esito positivo della misura e della copertura delle statistiche,
non sostituisce il gate legale finale. I risultati usano i fallback e le
assunzioni esplicitamente registrati sotto.

## Tempi osservati

| Voce | Durata |
| --- | ---: |
| Test completo | 7.980,7 s ≈ **2h13m01s** |
| Preparazione, senza riuso di fit o profili | **50,3 s** |
| Pool di pianificazione | **22m06,8s** |
| Pool di analisi | **1h49m50,2s** |
| Inizializzazione dei pool, sottofase | 9,45 s |
| Aggregazione per ID, sottofase | 0,29 s |
| Sigilli, sottofase | 1,94 s |
| Commit IndexedDB, sottofase | 4,75 s |
| Rilettura del risultato e verifica della sessione | 0,47 s |
| Lettura/esportazione delle evidenze | 4,54 s |

Le sottofasi del coordinatore sono già comprese nei tempi del percorso e non
vanno sommate di nuovo. Il lavoro cumulato misurato nei worker è 31.126,1 s,
circa 8h39m: le quattro esecuzioni si sovrappongono. La somma corrisponde al
98,3% di quattro volte il tempo dei pool; non è una misura di utilizzo CPU.
Include attese del sistema e GC dentro le operazioni.

| Lavoro cumulato dei worker, partizione senza doppio conteggio | Secondi | Quota |
| --- | ---: | ---: |
| Generazione voti nei due passaggi | 9.470,5 | **30,43%** |
| Assemblaggio legale nei due passaggi | 1.517,6 | **4,88%** |
| Perturbazioni, incluse validazioni e copie | 4.001,0 | **12,85%** |
| Scrutinio base e controfattuali, inclusa validazione | 16.043,2 | **51,54%** |
| Proiezioni | 35,0 | 0,11% |
| Conteggi fisici e residuo delle operazioni misurate | 58,6 | 0,19% |

Il base richiede in media 0,896 s; le alternative circa 0,863–0,916 s ciascuna,
oltre a 0,230–0,241 s di perturbazione. Non emerge una singola lista anomala:
il costo si ripete per tutte le 17 alternative. La generazione pura mediana
è 4,50 s nella pianificazione e 4,94 s nell'analisi, a quattro worker.

La durata informale di circa cinque ore riferita da Luca resta un'osservazione
distinta. Mancano misure nelle stesse condizioni: non attribuire il divario a
un'ottimizzazione, al browser headless o a una causa specifica.

## Memoria e storage

1.402 campioni. Intervallo mediano 5,69 s, massimo 6,01 s: la timeline non mostra
interruzioni lunghe. RAM fisica riportata da Windows: circa 15,49 GiB.

- Picco campionato privato dell'insieme dei processi Chrome: **4,87 GiB**.
- Picco della somma dei working set: **4,29 GiB**; le pagine condivise possono
  sovrapporsi e questo non è un consumo fisico esclusivo.
- Minimo campionato di RAM libera del sistema: **2,94 GiB**.
- Mediane private nei quattro quarti degli ID elaborati: **3,97 / 4,06 / 4,06 /
  4,01 GiB**. Non emerge una crescita progressiva evidente; questo non dimostra
  l'assenza di leak o esclude picchi fra i campioni.
- A fine calcolo il campione privato scende a circa 2,13 GiB dopo la chiusura
  del pool. Lettura/esportazione successive sono cronometrate separatamente,
  senza campionamento continuo della memoria.
- Uso stimato dell'origine: **28,20 MiB**. Payload logici: checkpoint circa
  24,67 MB, configurazione 1,28 MB, evidenze 35,17 MB e stato 0,12 MB. Sono
  contabilità diverse dai byte fisici su disco e non vanno confrontate come
  misure equivalenti.

Il suggerimento automatico specifico dell'analisi era due worker; la scelta
esplicita di quattro è stata eseguita ed è riuscita. Il precedente blocco con
otto worker resta riferito dall'utente, non riprodotto. La nuova campagna non
dimostra che otto siano utilizzabili né permette una scalatura lineare della
memoria. Mantenere quattro come riferimento della baseline, misurando picchi,
allocazioni e GC prima di rivedere il budget del pool.

## Avvisi e utilità degli eventi

19.000 **gruppi** di avvisi, non 19.000 fallimenti: mille gruppi della generazione
e 18.000 dei base/controfattuali. Codici e membership completi restano nelle
evidenze originali.

- `COMMON_CONTRAST_FALLBACK`: 10.000 occorrenze della generazione su mille ID;
  fallback dichiarati delle componenti non identificate.
- `I08_PROVISIONAL_SEATS`: 2.000 occorrenze base e 34.000 controfattuali;
  dotazioni provvisorie ricostruite dal censimento, non decreto ufficiale.
- `I13_INTEGER_SEAT_REMOVAL`: 557 occorrenze base su **413 ID**, 9.472 nelle
  alternative su 422 ID. Il fallback ha un peso interpretativo reale e non va
  escluso o modificato per migliorare i tempi.
- Presenti anche `I03_DRAW`, `I16_REUSED_RECIPIENT_REMAINDER` e
  `I07_CROSS_REGION_RECOVERY`; nessuna di queste righe è stata soppressa o
  riclassificata. Ad esempio I16 compare in sei ID base e I07 in un ID base.

Quattordici alternative hanno cambiamenti osservati; PaP/PRC, DSP e Ora non ne
hanno in questa serie. Non è prova di probabilità reale nulla e non autorizza
a saltare tali liste. Noi Moderati ha **quattro** aumenti propri nel totale
nazionale: il risultato resta utile e consultabile. UDC non ha cambiamenti
propri nazionali, ma modifica altri destinatari: le sole probabilità del
beneficiario diretto non rappresenterebbero l'obiettivo dell'analisi.

## Priorità VE-06 basate sulle evidenze

1. **Profilare validazione, copie e calcolo legale separatamente.** Il codice
   valida e clona in `assembly.ts`, nell'adattatore di perturbazione e di nuovo
   all'ingresso di `runPoliticsReformScrutiny`. Da questo percorso e dai contatori
   si deducono circa 37.000 passaggi di validazione completa; la loro durata
   specifica non è misurata da questi timer. Cercare un passaggio interno sicuro
   dell'input già validato e posseduto, con riuso degli invarianti per il medesimo
   ID, conservando il confine pubblico rigoroso e l'isolamento delle mutazioni.
2. **Profilare M02 e il doppio passaggio.** La pianificazione ricostruisce anche
   l'input legale per leggere pochi conteggi fisici. Studiare un producer dedicato
   e gli indici/allocazioni della generazione, mantenendo identici disponibilità,
   override, TAA, limiti, seed e distribuzioni. Eventuali cache fra i passaggi
   devono avere budget e dimensioni misurati; non trattenere mille input in RAM.
3. **Profilare gli stadi dello scrutinio dopo aver separato la validazione.**
   Cercare indici e scansioni ripetute, invarianti di candidature/geografia e
   allocazioni. Il 51,5% non può essere attribuito interamente alla ripartizione
   dei seggi: include anche il controllo/copia iniziale e il risultato.
4. **Misurare memoria viva e churn/GC con gli interventi precedenti.** Il dato
   attuale orienta verso strutture temporanee e copie come ipotesi, non ne prova
   il costo. Storage, hash e presentazione sono priorità secondarie per il tempo
   totale; non iniziare con una riscrittura della cache durevole.

Profilazione diagnostica su pochi ID dello stesso snapshot e con lo stesso h;
non cambiare N e quindi h implicitamente nel confronto. Gli ID con fallback
devono restare fra i replay di correttezza, senza nuove estrazioni sostitutive.
Le modifiche agli algoritmi non sono parte di questa revisione. Aggiornati
[piano](../../tasks/politics-vote-effect.md) e TODO: VE-05 concluso, VE-06 pronto
per profiling/implementazione; VE-07 UI e VE-08 matrice finale restano successivi.
