# VE-01: contratti e pianificazione dell'effetto del voto

Implementata la prima fase del [piano](../../tasks/politics-vote-effect.md),
lasciando aperta in [TODO](../../../TODO.md) l'analisi complessiva a partire da
VE-02. Il nuovo dominio `web/src/lib/politics/vote-effect/` contiene contratti
versionati, registry delle due leggi, snapshot autonomo e immutabile dello
scenario e identità deterministica della richiesta. Il numero di simulazioni
è indipendente da quello del draft, proposto a 1.000 ma ammesso anche pari a 1.
La prevalidazione riusa dominio, coppie e dipendenze dichiarate dello scenario;
il caricamento/checksum dei byte resta nel percorso di preparazione futuro.

Il catalogo proietta le geografie e dotazioni esatte già decodificate in
destinazioni legali, schede fisiche e bacini di scala. Mantiene separati i
namespace delle Camere, TAA fisico/derivato e uninominali Rosatellum privi di
plurinominale. I riferimenti dei seggi provengono dalle dotazioni senza premio,
con bacino legale superiore quando manca una dotazione autonoma; non dagli
eletti osservati. Le liste votabili usano candidature effettive e scope delle
coalizioni, con ragioni esplicite per assenza, presenza parziale e Altre liste.

La pertinenza dei collegi congiunti richiede un comune condiviso. La proposta
automatica della controparte richiede una corrispondenza comunale univoca su
tutto il collegio; codici, nomi o unitId uguali non attestano un overlay
subcomunale comune. Questa scelta conservativa evita di trasformare due
ricostruzioni marginali in una falsa geografia esatta.

Il planner streaming applica la formula con K=10 e N richiesto, potenze di 10
anche per il manuale e limiti comuni dell'1% e dell'elettorato residuo. Mantiene
gli ID non generabili come copertura ignota e non termina prima di aver
registrato tutti gli ID. Quoziente e percentuali sono calcolati con BigInt,
evitando errori di frontiera e perdita di precisione negli aggregati. La
ripartizione fisica usa elettorato, capacità e resti maggiori con pareggio
deterministico, senza consumare RNG e senza cambiare il totale fra liste.

Estratto il limite esistente della membership in
`execution/simulation-limits.ts`, riusato dall'esecuzione ordinaria e dallo
snapshot dell'analisi. Nessuna nuova soglia minima o modifica di legge, modello,
formato di scenario/risultato/archivio o defaults generati.

## Verifica

Da `web/`, eseguiti i test mirati:

```powershell
npm test -- src/lib/politics/vote-effect src/lib/politics/execution/lifecycle.test.ts src/lib/politics/execution/compute-packet.test.ts
npm run check
```

64 test passati in cinque file: 57 nuovi sui contratti/pianificazione e sette
sui confini ordinari di risorse e compute packet. Coperti tutte le quattro
coppie legge/modello, isolamento del draft e delle opzioni asincrone, N invalido
o modificato, geografie ambigue/non pertinenti, candidature parziali, speciali,
bacini senza seggi autonomi, frontiere delle potenze, cap globali e manuali,
coperture fallite, commit riordinati e conservazione dei voti su piccoli casi
esaustivi di capacità. `npm run check` concluso con zero errori e zero avvisi;
verificati inoltre riferimenti documentali e `git diff --check`.

## Limiti

Nessuna campagna di accettazione o performance lunga e nessuna rigenerazione
di dati. I casi esaustivi sono piccoli test numerici, non simulazioni nazionali.
VE-01 non esegue generazione, fitting, scrutinio o worker: il planner riceve
conteggi fisici compatti già validati. Producer delle osservazioni, perturbazioni
legali, aggregazione delle misure, binding di esecuzione, cache persistente e
pagina dedicata restano VE-02–VE-04. La nuova richiesta rappresenta una
configurazione; la sua chiave non sostituisce la futura provenienza dei byte
e dell'implementazione effettivamente usati.
