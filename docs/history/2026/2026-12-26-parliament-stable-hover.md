# Evidenziazione stabile tra i pallini del Parlamento

Sostituito `g:hover` con l’identità dell’ultimo gruppo incontrato dal puntatore,
conservata attraversando gli spazi bianchi tra i pallini. Incontrare un altro
gruppo sposta l’evidenziazione; uscire dall’SVG o entrare nel semicerchio centrale
trasparente la cancella. Tornando dal centro negli spazi bianchi, l’evidenziazione
riparte soltanto quando si incontra un pallino.

`parliamentLayout` restituisce centro e raggio interno anche per layout vuoti;
le coordinate dei pallini e l’area centrale SVG condividono questi valori.
`parliamentGroupLayout` conserva i metadati insieme alla geometria stabile.
Non sono necessari confini per ogni gruppo, timer o scansioni a ogni movimento.

Lo stato temporaneo usa una derived sovrascrivibile, invalidata dal cambio di
layout o gruppi, senza effetti. Se la nuova vista sostituisce un gruppo sotto
il puntatore fermo, il browser può emettere subito `pointerenter` per il nuovo
gruppo. I contatti touch non attivano l’hover. L’area centrale non ha azioni di
clic, focus o semantica accessibile; selezione e focus mantengono le proprie
evidenziazioni indipendenti.

## Verifica

Da `web/`:

- `npx vitest run src/lib/politics/parliament.test.ts`: 5 test passati; verificata
  anche la separazione fra pallini e semicerchio centrale e il contratto vuoto.
- `npx playwright test --config playwright.majority.config.ts --grep "hover crosses|focus stays|dots, partial"`:
  3 test passati. La nuova prova usa movimenti reali del mouse a 1280 e 360 px:
  pallino, spazio bianco verificato con hit testing, stesso gruppo, gruppo diverso,
  centro, ritorno nello spazio vuoto e uscita. Verifica inoltre cambio vista/ramo
  e conservazione della selezione cliccando nel centro. Restano coperte tastiera,
  focus, suggerimenti e interazioni precedenti.
- `npm run check`: zero errori e avvisi. Svelte MCP autofixer: nessun problema.
- `git diff --check`: passato.

Log in `data/derived/parliament-hover/{browser,unit,check}.log`; report in
`web/test-results/parliament-hover/report.json`, immagini in `artifacts/`.
Solo verifiche sintetiche mirate con Chromium, nessuna campagna lunga.
