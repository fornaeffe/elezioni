# Runtime dell'analisi dell'effetto del voto

VE-03 implementa il motore descritto nel
[piano](tasks/politics-vote-effect.md#ve-03--preparazione-autonoma-worker-e-ripresa).
La pagina e la presentazione interattiva appartengono a VE-04.

## Ingresso e client

`web/src/lib/politics/vote-effect/client.ts` espone `createVoteEffectClient(basePath)`.
La factory costruisce il coordinatore con un URL di worker gestito da Vite.
La creazione del client non apre una campagna né avvia fitting.

Il flusso è:

1. `prepare(scenario, N, source?, progress?)`: valida lo scenario, usa $N$
   indipendente dal draft e prepara gli input. Il valore predefinito è 1.000;
   qualunque intero positivo entro il limite comune di metadata è ammesso.
   Restituisce snapshot, catalogo delle destinazioni, riuso e capacità stimata.
2. `start({ id, owner, destinations, mode?, increment? }, progress?)`: crea una
   sessione indipendente e svolge pianificazione e confronti. In un rinnovo
   congiunto `mode` predefinito è `joint`; l'incremento è automatico salvo
   richiesta manuale. L'interfaccia deve fornire le destinazioni delle camere
   selezionate usando il catalogo e gli helper geografici VE-01.
3. `cancel()` attende la conclusione dell'operazione interrotta. `resume(id, owner)`
   riparte dal prefisso salvato; `load`, `list`, `evidence` e `delete` permettono
   consultazione e gestione senza fitting. `evidence` legge pagine di massimo
   128 ID di una fase, con diagnostica e tempi, senza trasferire stati numerici.
4. `await close()` chiude il coordinatore e i worker posseduti, con un limite
   temporale alla procedura di disposal.

`start` rilascia il contesto preparatorio dopo averne salvato il checkpoint.
Un nuovo avvio richiede `prepare`; la ripresa usa direttamente lo snapshot
posseduto dalla sessione. ID e proprietario sono obbligatori; il proprietario
separa i workspace locali e non costituisce un meccanismo di autenticazione.

L'eventuale `source` contiene `{ scenario, checkpoint }`, con lo scenario
originale del checkpoint. Il worker ordinario lo valida contro quello scenario
completo e poi prepara il nuovo scenario, lasciando alla cache per stage la
decisione sul riuso. Cambiare soltanto $N$ riusa fitting e profili compatibili,
senza riscrivere il binding di un checkpoint portabile. Un checkpoint facoltativo
incompatibile produce una nota e preparazione ordinaria; la ripresa richiede
invece il checkpoint numerico posseduto dalla sessione M02 e lo valida rigidamente.

## Calcolo e copertura

Il coordinatore riusa il worker ordinario per asset verificati, fitting e cache
preparatoria. Lo chiude prima di allocare il pool dell'analisi. I compute worker
ricevono soltanto input preparati, richiesta e layout verificati con un'identità
specifica di implementazione che copre entrambi gli entry point dell'analisi.

La prima fase genera gli ID $1,\ldots,N$ senza scrutini e accumula somme,
copertura e limiti fisici. Il planner sceglie un unico $h$ con la formula VE-01,
$K=10$ e potenze intere di dieci. Il limite comune considera l'1% dei voti
validi e gli elettori disponibili in tutte le osservazioni utilizzabili.
Un piano bloccato viene salvato con la sua motivazione.

La seconda fase rigenera deterministicamente un input per ID, esegue il base
ordinario e poi le alternative ammesse, una alla volta. Ogni scrutinio usa il
normale contesto di casualità appena inizializzato. Gli input modificati
mantengono elettorato, voti alle altre liste e preferenze originali. I risultati
completi e le matrici dei delta non vengono conservati: il worker restituisce
delta compatti e diagnostica, il coordinatore aggiorna le sette colonne VE-02.

Un ID non generabile nella pianificazione conserva il proprio errore e viene
contabilizzato come ignoto nei confronti, senza ritentare la generazione.
Errori del base e delle singole alternative restano distinti, con codice,
nome, causa e stack. Gli esiti legali parziali mantengono gli intervalli del
ledger; gli avvisi di generazione e gli avvisi legali non informativi sono
conservati con l'ID e l'eventuale lista modificata.

Ogni commit contiene tutte le alternative di un ID. Le statistiche usano sempre
$N$, anche dopo interruzioni o errori; gli ID mancanti contribuiscono ai limiti
di probabilità e media. Non vengono estratti ID sostitutivi né esclusi risultati
perché osservano meno di dieci eventi.

## Persistenza e ripresa

`elezioni-vote-effect-v1` contiene quattro object store: configurazioni immutabili,
stati/aggregati, checkpoint posseduti dall'analisi ed evidenze ordinate per fase e ID. Non vi sono
riferimenti obbligatori a draft, risultati ordinari o loro archivi.

La creazione salva configurazione, stato iniziale e checkpoint in una transazione.
Scenario, catalogo e layout vengono scritti e sigillati una sola volta.
Ogni aggiornamento salva soltanto stato compatto ed evidenza, riferendosi
all'impronta della configurazione, con compare-and-swap della revisione. Il pool
ordina i commit e mantiene al massimo un risultato in attesa per worker.
Il planner salva il solo prefisso e i contatori/minimi; l'aggregatore salva le
colonne, senza riscrivere un vettore lungo $N$ a ogni commit.

Il binding per l'intera analisi comprende implementazioni, scenario, chiavi
degli stage, contenuti preparati e checkpoint numerico. La verifica del
trasporto conserva l'identità del grafo; quella di replay confronta tutti i
contenuti e tollera una diversa condivisione degli oggetti dopo reidratazione.
Non vengono aggiunte impronte degli input legali per simulazione. La catena di
hash delle evidenze protegge invece integrità, appartenenza degli ID e coerenza
con il prefisso salvato. La verifica della catena legge pagine di 64 righe.

In caso di annullamento vengono scartati i risultati non ancora committati.
La cooperazione fra alternative permette al worker di ricevere l'annullamento;
uno scrutinio sincrono già iniziato deve prima terminare. La ripresa verifica
manifesto, evidenze, checkpoint, asset e binding prima di continuare. Un nuovo
$N$ produce un'altra richiesta: non estende gli aggregati di un piano precedente.

Un errore di quota restituisce `VOTE_EFFECT_STORAGE_QUOTA` e lascia disponibile
il prefisso durevole precedente. Solo una scelta esplicita, tramite
`storage('temporary', { id, owner })`, lo copia in memoria dopo verifica.
La modalità temporanea si perde chiudendo il worker; il salvataggio persistente
precedente rimane intatto. `storage('persistent')` torna alla cache durevole.
La modalità scelta è inclusa nell'avanzamento. La cancellazione elimina tutti
gli store posseduti dalla sessione.

Il budget aggiunge al pool ordinario un secondo scratch legale per worker,
considerando base e controfattuale insieme. È una stima prudenziale; restano
il tetto automatico di quattro worker e i vincoli CPU/memoria comuni. Tempi
e consumo su dati nazionali richiedono VE-05 e non sono dimostrati dai test ridotti.

## Verifica

Da `web/`:

```powershell
npm run test:vote-effect
npm run check
npm run check:data
npm run test:vote-effect:browser
$env:BASE_PATH = '/elezioni'
npm run test:vote-effect:browser
Remove-Item Env:BASE_PATH
```

La prova browser richiede il browser Playwright installato. È possibile
scegliere un canale locale con `PLAYWRIGHT_CHANNEL=chrome`.
I report browser sono in `data/derived/vote-effect-ve03/browser*.summary.json`.
La [diagnosi del runner](history/2026/2026-12-31-playwright-windows-temp-acl.md)
documenta la DACL nulla della cartella temporanea locale e le prove pulite
ottenute usando `TEMP`/`TMP` con normali permessi ereditabili. Dopo il reset
comunicato dall'utente, i controlli alla radice e sotto `/elezioni` passano anche
nell'ambiente standard. Il codice dei worker non ha richiesto modifiche.
Questi comandi sono verifiche compatte, non campagne di accettazione nazionale.
