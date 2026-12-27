# Baseline CP-01 dopo i fissaggi manuali espliciti

## Diagnosi e modifica approvata

Luca ha segnalato il fallimento di `acceptance:reform` nel branch
`single-candidate-results`. I report salvati in
`data/derived/acceptance-release/` registrano 1.507 test passati e un solo
fallimento: il confronto M01 CP-01 con la baseline storica v2. I controlli
browser non erano stati avviati.

Il confronto mirato ha isolato una sola differenza nei campi esistenti:
`candidatureSha256` della simulazione 7 del caso `manual`. L'esclusione delle
persone manuali dai gruppi di riuso, approvata e introdotta in `90f8afa`, cambia
gli indici delle selezioni sintetiche. In questo caso cambiano 20 slot ordinari
sintetici; la persona manuale occupava già soltanto lo slot dichiarato.
Un confronto diagnostico con il generatore precedente ha riprodotto esattamente
le candidature correnti applicando la sola esclusione dal gruppo di riuso.
Voti, statistiche, input, conteggi, identità e gli altri sei casi coincidono.

Su approvazione di Luca, il test usa ora
`web/tests/fixtures/common-politics-baseline-m01-explicit-slots.json`.
La fixture storica v2 resta invariata. La nuova fixture registra la revisione
della politica e aggiunge `manualCandidateSlots`, raccolti dalle candidature
ordinarie, del premio e speciali effettivamente generate. Il confronto esatto
dei record M01 rimane attivo; un'asserzione indipendente dalla nuova snapshot
verifica che `cp01-person` occupi esclusivamente il fissaggio ordinario
dichiarato. Nessuna modifica alla generazione o ai formati runtime.

La [guida alle baseline](../../common-politics-scenario/baselines.md) descrive
il confine tra evidenza storica e aspettative correnti. Il TODO mantiene aperta
la verifica completa affidata a Luca.

## Verifica e limiti

- `npm test -- --maxWorkers=2 scripts/acceptance/common-politics-baseline.test.ts`:
  un test passato, durata complessiva 5,23 secondi.
- `npm run check:data`: passato.
- Confronto strutturale della nuova fixture con quella v2: esclusi i nuovi
  campi degli slot, cambia solo l'hash delle candidature di `manual`.
- Nessuna campagna acceptance completa eseguita dall'agente. Da `web/`, Luca
  può rilanciare `npm run acceptance:reform`; l'esito completo resta da acquisire.

Report del collettore, confronti diagnostici e log mirati sono conservati in
`data/derived/single-candidate-diagnosis/`; i nuovi log sono
`explicit-slots-test.log` ed `explicit-slots-types.log`.
