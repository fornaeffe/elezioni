# VE-06 — Ottimizzazioni condivise e stima centrale preliminare

Implementata la ricerca/ottimizzazione di
[VE-06](../../tasks/politics-vote-effect.md#ve-06--ricerca-e-implementazione-delle-ottimizzazioni),
partendo dalla [baseline VE-05](2027-01-01-vote-effect-baseline-review.md).
[Decisioni tecniche, valutazione delle attese/Wasm e comandi](../../politics-vote-effect-optimizations.md).
Le campagne nazionali lunghe restano da lanciare a Luca.

## Cambiamenti e motivazioni

- Il validatore riforma possiede copie immutabili e certificati deboli locali.
  L'ordinario e l'analisi possono eseguire lo scrutinio dell'input già validato
  senza ripetere copia e controllo integrale. I controfattuali condividono solo
  sottoalberi immutabili. Voti, capacità e preferenze restano sempre verificati;
  i controlli statici sono riusati soltanto su identità invarianti già validate.
  Flag, cast, shallow freeze, JSON e trasporti worker non falsificano la prova.
- Il recupero dei seggi indicizza le comunicazioni geografiche e le figure,
  riusa le graduatorie di preferenze per chiamata e mantiene controlli pubblici,
  ordine dei sorteggi, disponibilità e prenotazioni per singola vacanza.
  Il profilo aveva identificato queste scansioni come costo dominante residuo.
- Compilazione degli elenchi di campi dello schema JSON una volta; deduplica
  per identità della provenienza; contesti M02 con quattro stream lazy senza
  lookup `Map` per scalare, conservando esattamente nomi e consumo dei draw.
- Corretto un difetto nella preparazione comune: un ripristino numerico
  verificato ora popola la cache degli stage come un fitting nuovo. Prima,
  validare il checkpoint nello scenario originale in un worker appena creato
  non bastava a evitare un nuovo fitting nel successivo scenario con N diverso.
  La verifica con cache inizialmente svuotata ha esposto il problema ed è
  passata dopo la correzione; non viene cambiata l'identità del checkpoint.
- Nessuna modifica delle distribuzioni, dei fallback legali, delle liste da
  esaminare, dei denominatori, dello storage o del budget dei worker.
  Quattro resta il riferimento nazionale già riuscito; otto non viene riprovato.

La prima estrazione del percorso immutabile, presa da sola, **rallentava** il
recupero a causa delle scansioni su array frozen. Non è stata considerata un
successo prestazionale: sono stati introdotti indici e riuso delle graduatorie
prima di concludere il lavoro. È un caso in cui eliminare copie senza correggere
le scansioni non basta.

## Decisione di Luca su h

È stata spiegata la distinzione tra attesa matematica e proiezione centrale:
M01/M02 applicano trasformazioni non lineari e il valore centrale non integra
la distribuzione futura. Neppure un'attesa esatta determina il minimo delle
capacità su tutti gli ID. Luca ha scelto **mostrare anche una stima centrale
preliminare**, mantenendo la pianificazione esatta.

La pagina offre «Stima h senza simulazioni». Prepara il modello, con fitting
M02 se necessario, poi calcola h centrale senza simulare voti/candidature o
scrutini. Per M02 usa la superficie già preparata, senza riestrarre i pareggi
fissi della ricostruzione dell'elettorato. Tiene conto degli override fisici,
dei voti solo al candidato/soggetto e della sovrapposizione TAA. M01 usa il
supporto senza shock e arrotondamento stabile nella stessa aggregazione.

La UI distingue il suggerimento da h confermato. N/destinazioni aggiornano
solo il suggerimento; lo zero interno segnala assenza di margine centrale e
non viene proposto come incremento eseguibile. La preparazione è riusata
all'avvio; un nuovo N passa dal checkpoint nel suo scenario originale e dai
controlli di cache per stage. Annullamento, cambio sorgente/storage e consumo
della preparazione invalidano il riuso appropriato. Nessuna sessione viene
creata dal suggerimento. L'ingresso nella pagina continua a non avviare fitting.

## Profili e replay

Nuovi runner diagnostici `vote-effect-profile.ts` e `vote-effect-profile-report.ts`.
Accettano 1–5 ID dello snapshot invariato e h esplicito, conservano riepilogo,
CPU, heap sampling, GC e impronte integrali di input/esiti per base e alternative.
Non sono un gate né sostituiscono i risultati e le evidenze della baseline.

Tutte le prove locali hanno usato lo stesso `scenario.json` della baseline,
**N=1.000, ID 1 e 2, h=1.000, 17 alternative**, in un singolo processo Node.
Il numero diagnostico di ID non ha ridefinito N o h. Le rigenerazioni non
hanno sostituito ID falliti né ripetuto fallimenti legali approvati.

Evidenze, da leggere partendo dai rispettivi `profile.summary.json`:

- `data/derived/vote-effect-profile-before/`: codice prima degli interventi;
  657 eventi GC, circa 2.514 ms cumulati. Il profilo distingue `structuredClone`,
  controlli di schema/dominio, recupero, metadati e generazione M02.
- `data/derived/vote-effect-profile-ownership/`: passaggio intermedio con
  immutabilità, prima degli indici. Parità integrale verificata; regressione
  del tempo di recupero, quindi non una configurazione da proporre.
- `data/derived/vote-effect-profile-indexed/`: indici e graduatorie riusate.
  Parità integrale verificata. I 34 scrutini controfattuali passano da 24.286 a
  14.023 ms nella misura strumentata di questa coppia di prove; le perturbazioni
  da 6.173 a 5.045 ms. GC: 426 eventi, circa 1.665 ms. Questi dati intermedi
  non isolano ogni intervento e non stimano il guadagno nazionale.
- `data/derived/vote-effect-profile-final/`: ulteriore replay con controlli
  invarianti condivisi; durante la misura erano attive altre verifiche locali.
  Non usarlo per attribuire accelerazioni o regressioni.
- `data/derived/vote-effect-profile-final-isolated/`: replay senza altri runner
  locali. Ha mostrato tempi diffusamente maggiori anche nella preparazione,
  circa 158 s contro i circa 42 s iniziali. Tre brevi pause del debugger hanno
  verificato che il processo avanzasse; questo campione resta diagnostico,
  non un confronto temporale controllato.

Il `comparison.summary.json` nell'ultima directory certifica **parità completa**
per entrambi gli ID, base e tutte le 17 alternative. Registra anche i tempi
più alti dell'ultima prova, senza normalizzarli o sostituirli con quelli migliori.
Questo replay precede soltanto il successivo fix di popolamento della cache
al ripristino; il suo percorso parte da una preparazione nuova e non usa quel riuso.

Le impronte comprendono anche comunicazioni legali, diagnostica e sorteggi,
non soltanto gli eletti. Il costo di Inspector, heap sampling, clone/hash e
impronte dei payload è reale e non è il costo del percorso browser normale.
Heap sampling misura churn stimato, non memoria viva né picchi di RAM.
Per IPC/pool/IndexedDB restano le misure VE-05: non sono state presentate come
nuove misure Node. Le variazioni fra replay non giustificano una percentuale
unica di accelerazione end-to-end.

## Verifiche e limiti

Superati i test mirati dei contratti riforma, perturbazioni, recupero,
scrutinio/compute packet, runtime e controller. Verificate le quattro coppie
legge/modello della stima, assenza di forecast draw, ripetibilità e nessun
cambiamento nelle simulazioni successive. La comparazione fra input con
rami certificati e copie trasportate conserva anche gli errori diagnostici.

Log completi in `data/derived/ve06-*.log`: `runtime` (151 test),
`central-final` (149 test), `parity` (90 test, incluse verifiche numeriche e
campo M02). I gruppi si sovrappongono e non vanno sommati. Il gruppo `parity`
ha richiesto circa 80 s; non è una campagna nazionale.
Il controllo finale mirato di stima, annullamento e ripristino con cache vuota
passa in `ve06-final-reuse.log`: tre test selezionati, diciotto non selezionati
dal filtro; non è un rapporto di accettazione completo.

I quattro test browser della pagina passano con stima e riuso prima dell'avvio,
modifiche N senza calcolo, risultato, refresh e CSV. Riepilogo in
`data/derived/vote-effect-ve04/browser.summary.json`, log `ve06-browser.log`.
Superati `npm run check` e il typecheck dei runner/preparazione; il correttore
Svelte ufficiale non ha segnalato problemi al componente modificato.

Wasm valutato e non introdotto: la duplicazione e gli accessi a oggetti sono
priorità meglio affrontate nel codice condiviso attuale. Un kernel numerico
isolato resta possibile dopo profiling residuo, includendo trasferimenti,
precisione, sorteggi e compatibilità di hosting. Non sono stati misurati
speedup Wasm, SIMD o GPU e non vengono promessi.

Il confronto nazionale post-modifiche va ancora eseguito da Luca con
`npm run benchmark:vote-effect` da `web/`, quindi revisionato da
`campaign.summary.json`. VE-07 e la matrice finale VE-08 restano aperti. Il
nuovo build invalida la ripresa con implementazioni diverse come previsto;
non viene riscritto il binding di vecchie sessioni per farle ripartire.
