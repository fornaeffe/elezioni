# VE-05 — Sincronizzazione dell'import e diagnosi degli errori d'avvio

Luca ha segnalato il fallimento di
`baseline-2026-12-31T23-34-09-445Z-18800`: timeout di 60 secondi sul pulsante
«Avvia analisi», ancora disabilitato dopo l'import del file. La summary e la
ricevuta indicano arresto nel setup, senza fitting, simulazioni o campioni di
calcolo. Il vecchio runner non leggeva la sonda prima dell'avvio: `operationError`
era null e non era stata conservata una fotografia della pagina. Da quella
ricevuta non si può recuperare il messaggio iniziale esatto.

## Diagnosi riprodotta

Scenario e asset esatti della build superano la verifica offline; l'ispezione
senza fitting termina in circa mezzo secondo e produce 87 destinazioni.
L'import normale è riuscito nelle prove brevi. Il runner però usava
`setInputFiles` senza attendere l'abilitazione del campo: Playwright invia il
change anche mentre il fieldset è disabilitato e l'indice IndexedDB è ancora
in caricamento. Il worker accetta una sola operazione attiva e può rifiutare
`inspect` con `VOTE_EFFECT_BUSY`. La pagina conserva l'errore e il catalogo resta
assente, quindi il pulsante rimane disabilitato. Il timeout ne nascondeva la causa.

Riprodotto lo stesso blocco con **profilo nuovo**, scenario nazionale del
tentativo fallito e un ritardo controllato di un secondo sull'apertura IndexedDB
del worker statico. La fotografia mostra `VOTE_EFFECT_BUSY`, «Scenario non
caricato» e pulsante disabilitato. Questa è la causa di concorrenza dimostrata
dalla riproduzione; il codice originario del tentativo di Luca non era stato
salvato. Le evidenze locali sono in
`data/derived/vote-effect-setup-fix/delayed-index-fresh.json` e nel log associato.
Il tentativo nazionale originale e il suo profilo sono rimasti intatti.

## Correzione

- Helper condiviso del runner: attesa della conferma RPC dell'indice e del
  controllo sorgente abilitato, poi import e attesa della conferma `inspect` e
  dell'abilitazione dell'avvio. Non aumenta i timeout e non ritenta RPC rifiutate.
- La sonda distingue inizializzazione, ispezione e scenario pronto e registra
  l'azione che ha prodotto un errore. Il runner conserva questi dati anche
  quando fallisce prima di creare una sessione. Errori di storage, asset e
  parsing interrompono subito l'attesa con codice/messaggio e stato della pagina.
- `benchmark:vote-effect:preflight` verifica scenario nazionale, dati e collegi
  usando il percorso vero, senza premere avvio. Flag e directory dedicati
  impediscono di confonderlo con una campagna eseguita.
- `test:vote-effect:setup` verifica il worker statico su dati nazionali con
  apertura IndexedDB rallentata, errore di storage, asset mancante e file
  malformato. L'errore di storage ha anche verificato che un'abilitazione della
  UI non preceda la lettura del fallimento RPC: entrambi i segnali sono richiesti.

Nessuna modifica a pagina, generazione, scrutinio, persistenza o criteri legali.
La campagna completa resta manuale e mantiene 1.000 ID, quattro worker, i due
Emilia-Romagna P01, h automatico e budget operativo di dodici ore.

## Verifica

Evidenze mirate sotto `data/derived/vote-effect-setup-fix/`, escluse da Git.
La suite di avvio passa **4/4 casi** (nessuno skip/retry). Il primo tentativo
della nuova suite, che ha rilevato la necessità di attendere anche la conferma
RPC nel caso di storage fallito, è conservato in `setup.first-attempt.*`.
- `npm run check`: zero errori e avvisi; `npm run check:data`: superato.
- Unit mirate `scripts/acceptance/vote-effect-campaign.test.ts`: **5/5 passate**,
  inclusi i vincoli del preflight e la sua esclusione reciproca con lo smoke.
- `benchmark:vote-effect:preflight`: **superato**, circa sette secondi di test,
  dopo la build. Report in
  `data/derived/vote-effect-resources/preflight-2026-12-31T23-52-20-547Z-13004/`.
- `benchmark:vote-effect:smoke`: **superato**, due ID e circa dieci secondi di
  test dopo la build. Report in
  `data/derived/vote-effect-resources/smoke-2026-12-31T23-52-41-628Z-4596/`.

Il preflight non avvia fitting o scrutini; lo smoke usa soltanto due simulazioni
sintetiche. Non è stata rilanciata dall'agente la campagna completa da 1.000
simulazioni.

Comandi d'uso nella [guida della campagna](../../politics-vote-effect-campaign.md);
sequenza delle attività nel [piano](../../tasks/politics-vote-effect.md).
