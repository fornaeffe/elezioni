# Indicatore di focus del Parlamento sui singoli pallini

Il clic su un pallino dava focus al gruppo SVG e il browser ne disegnava
l’ingombro rettangolare. Sostituito quel contorno con un bordo nel colore di
focus sui singoli pallini, tramite CSS locale in `ParliamentChart.svelte`.
Il bordo si applica al gruppo con `:focus-visible` e quando la corrispondente
voce della legenda ha focus. Gli anelli di selezione, anche parziale, restano
indipendenti. I pulsanti della legenda conservano il contorno globale di focus;
nessuna modifica alla selezione o alla navigazione da tastiera.

## Verifica

- Nuovo test browser: prima della correzione falliva sull’outline dopo il clic;
  dopo verifica assenza del rettangolo, focus visibile sui pallini, distinzione
  dall’anello di selezione e azioni Enter/Spazio su gruppo e legenda.
- `npx playwright test --config playwright.majority.config.ts --grep "focus stays|dots, partial"`:
  due test passati, compresa la precedente prova delle interazioni e del mobile.
- `npm run check`: zero errori e avvisi. Svelte MCP autofixer: nessun problema.
- `git diff --check`: passato.

Log in `data/derived/parliament-focus/{red,green,check}.log`; report in
`web/test-results/parliament-focus/report.json`, immagini e prove in `artifacts/`.
Verifiche con Chromium e fixture sintetica; nessuna campagna lunga eseguita.
