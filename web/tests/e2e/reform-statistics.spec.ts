import { seedPresentationSession } from '../fixtures/presentation-session';
import { expectStatusError } from '../fixtures/common-page';
import { currentBrowserSession, currentArchive } from '../fixtures/current-browser-session';
import { fileURLToPath } from 'node:url';
import { build } from 'vite';
import { expect, test } from '../fixtures/editor-preparation';
import type { ReformGenerationScenario } from '../../src/lib/politics/reform-2026/generation-types';
import { multipleSeriesResult, statisticalResult, refinementResult, constituencyResult, archivedConstituencyResult } from '../fixtures/statistical-result';
import { positionTable, positionColumns } from '../../src/lib/politics/reform-2026/election-probability';
import { createDefaultCommonPoliticsScenario } from '../../src/lib/politics/scenario/defaults';
import { reformSeriesTable } from '../../src/lib/politics/reform-2026/result-series';

test('result sections distinguish pending requests, empty bonus results and independent failures', async ({ page }) => {
  await page.addInitScript(() => {
    const original = Worker.prototype.postMessage;
    const held = new Map<string, { worker: Worker; message: any }[]>();
    const actions = new Set(['statistics-bonus', 'statistics-endowments', 'statistics-box']);
    Worker.prototype.postMessage = function (message: any, options?: any) {
      if (message.type === 'result-service' && actions.has(message.action)) {
        const requests = held.get(message.action) ?? [];
        requests.push({ worker: this, message });
        held.set(message.action, requests);
      } else original.call(this, message, options);
    };
    (window as any).releaseStatistics = (action: string, outcome: 'empty' | 'error' | 'real') => {
      actions.delete(action);
      for (const { worker, message } of held.get(action) ?? []) {
        if (outcome === 'real') original.call(worker, message);
        else worker.dispatchEvent(new MessageEvent('message', { data: {
          type: 'result-service', requestId: message.requestId, ok: outcome === 'empty',
          ...(outcome === 'empty' ? { data: [] } : { error: { code: 'RESULT_SERVICE_ERROR', message: 'Controlled section failure' } }),
        } }));
      }
      held.delete(action);
    };
  });
  const session = await currentBrowserSession();
  const scenario = session.scenario as unknown as ReformGenerationScenario;
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  const archive = refinementResult(scenario);
  // The storage fixture supplies this common executed scenario to the viewer.
  // Match its IDs: the majority catalogue intentionally rejects the unrelated
  // constructed-* owners retained by the older statistical presentation fixture.
  const executed = createDefaultCommonPoliticsScenario();
  const national = archive.result.tables.find(t => t.name === reformSeriesTable)!;
  for (const row of national.rows) {
    if (row[national.columns.indexOf('Kind')] !== 'list') continue;
    const owner = national.columns.indexOf('Owner');
    const index = Number(String(row[owner]).replace('list:constructed-', '')) - 1;
    row[owner] = `list:${executed.subjects.lists[index].id}`;
  }
  await seedPresentationSession(page, currentArchive(archive, session));
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  const parliament = statistics.getByRole('region', { name: 'Parlamento', exact: true });
  await expect(parliament).toHaveAttribute('open', '');
  await expect(statistics.locator(':scope > details').nth(1)).toHaveAttribute('aria-label', 'Parlamento');
  await expect(parliament.locator('svg')).toHaveAccessibleName(/^Camera:/);
  expect(await parliament.locator('circle').count()).toBeGreaterThan(0);
  const composer = parliament.getByRole('region', { name: 'Compositore di maggioranze', exact: true });
  await parliament.locator('svg .seat').first().click();
  await expect(composer).toContainText('Selezione: ' + executed.subjects.lists[0].name);
  await expect(composer).toContainText('Soglia: 197 su 392');
  const seats = () => parliament.locator('svg .seat').evaluateAll(nodes => nodes.map(node => ({
    x: node.getAttribute('cx'), y: node.getAttribute('cy'), radius: node.getAttribute('r'),
    owner: node.parentElement!.getAttribute('aria-label'),
  })).sort((a, b) => Number(a.x) - Number(b.x) || Number(a.y) - Number(b.y)));
  const listSeats = await seats();
  const coalitionOwner = new Map(executed.subjects.lists.map(list => [list.name,
    executed.subjects.coalitions.find(c => c.id === list.coalitionId)?.name ?? list.name]));
  await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
  expect(await seats()).toEqual(listSeats.map(seat => ({ ...seat, owner: coalitionOwner.get(seat.owner!) ?? seat.owner })));
  await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('list');
  expect(await seats()).toEqual(listSeats);
  await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
  await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
  await expect(parliament.locator('svg')).toHaveAccessibleName(/^Senato:/);
  expect(await parliament.getByRole('listitem').count()).toBeGreaterThan(0);
  await page.setViewportSize({ width: 360, height: 800 });
  await parliament.scrollIntoViewIfNeeded();
  expect(await parliament.evaluate(node => node.scrollWidth <= node.clientWidth)).toBe(true);
  await parliament.screenshot({ path: test.info().outputPath('parliament-mobile.png') });
  await page.setViewportSize({ width: 1280, height: 900 });
  await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('camera');
  await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('list');
  await parliament.screenshot({ path: test.info().outputPath('parliament-desktop.png') });
  const bonus = statistics.getByRole('region', { name: 'Vincitori del premio', exact: true });
  await expect(bonus.getByRole('status')).toHaveText('Caricamento dei vincitori del premio…');
  await expect(bonus).not.toContainText('Nessuna assegnazione del premio disponibile.');
  const endowments = statistics.getByRole('region', { name: 'Dotazioni dei seggi per collegio e liste del premio', exact: true });
  await endowments.locator(':scope > summary').click();
  await expect(endowments.getByRole('status')).toHaveText('Caricamento delle dotazioni dei seggi…');
  const boxes = statistics.getByRole('region', { name: 'Percentuali simulate per lista', exact: true });
  await boxes.locator(':scope > summary').click();
  await expect(boxes.getByRole('status')).toHaveText('Caricamento delle percentuali simulate…');
  await page.evaluate(() => (window as any).releaseStatistics('statistics-endowments', 'error'));
  await expect(endowments.getByRole('alert')).toContainText('Impossibile caricare le dotazioni dei seggi');
  await expect(bonus.getByRole('status')).toBeVisible();
  await page.evaluate(() => (window as any).releaseStatistics('statistics-bonus', 'empty'));
  await expect(bonus).toContainText('Nessuna assegnazione del premio disponibile.');
  await expect(bonus.getByRole('status')).toHaveCount(0);
  await page.evaluate(() => (window as any).releaseStatistics('statistics-box', 'real'));
  await expect(boxes.getByRole('status')).toHaveCount(0);
  await expect(boxes.getByLabel('Raggruppamento dei boxplot')).toBeVisible();
});

test('disk statistics preserve exact ranks, unknown outcomes, bounded pages, ownership and archive content beyond 1000 runs', async ({ page, context }) => {
  const bundled = await build({ configFile: false, logLevel: 'error', resolve: { alias: { $lib: fileURLToPath(new URL('../../src/lib', import.meta.url)) } },
    build: { write: false, minify: false, lib: { entry: fileURLToPath(new URL('../fixtures/statistics.worker.ts', import.meta.url)), formats: ['es'], fileName: 'statistics-worker' } } });
  let code = '';
  for (const output of Array.isArray(bundled) ? bundled : [bundled]) if ('output' in output) for (const chunk of output.output) if (chunk.type === 'chunk' && chunk.isEntry) code = chunk.code;
  await context.route('**/statistics-test.js', route => route.fulfill({ contentType: 'text/javascript', body: code }));
  await page.goto(`${process.env.BASE_PATH ?? ''}/`);
  const fitFile = await currentBrowserSession();
  const result = await page.evaluate(fitFile => new Promise<any>((resolve, reject) => {
    const worker = new Worker('/statistics-test.js', { type: 'module' });
    worker.onmessage = e => { worker.terminate(); resolve(e.data); }; worker.onerror = e => reject(new Error(e.message)); worker.postMessage({fitFile});
  }), fitFile);
  expect(result.ok, result.error).toBe(true);
  expect(result.overview).toMatchObject({ requested: 1201, saved: 1201, legacy: false });
  const bonusPositions = result.positionMetrics['capolista-bonus'].rows[0];
  const otherPositions = result.positionMetrics['capolista-no-bonus'].rows[0];
  expect(bonusPositions).toMatchObject({ denominator: 600, observed: 1199 });
  expect(bonusPositions.positions[0]).toMatchObject({ wins: 450, known: 600 });
  expect(otherPositions).toMatchObject({ denominator: 599, observed: 1199 });
  expect(otherPositions.positions[0]).toMatchObject({ wins: 598, known: 598 });
  expect(result.stats).toMatchObject({ requested: 1201, known: 1200, missingY: 1, missingX: 0 });
  const values = Array.from({ length: 1201 }, (_, i) => ((i + 1) % 101) / 10).sort((a, b) => a - b);
  expect(result.stats.distribution).toMatchObject({ count: 1201, min: 0, max: 10, q1: values[300], median: values[600], q3: values[900] });
  expect(result.stats.bins.flatMap((b: any) => b.outcomes).filter((o: any) => o.seats === null).reduce((n: number, o: any) => n + o.count, 0)).toBe(1);
  expect(result.college.distribution.min).toBe(12.345678 + .000001);
  expect(result.college.bins).toHaveLength(1);
  expect(result.entitlement.known).toBe(1201);
  expect(result.entitlement.bins[0].outcomes).toEqual([{ seats: 1, count: 1201 }]);
  for (const filter of ['awarded', 'not-awarded']) {
    const subset = Array.from({ length: 600 }, (_, i) => ((2 * i + (filter === 'awarded' ? 1 : 2)) % 101) / 10).sort((a, b) => a - b);
    const quantile = (p: number) => { const rank = 599 * p, lower = Math.floor(rank); return subset[lower] + (subset[Math.ceil(rank)] - subset[lower]) * (rank - lower); };
    expect(result.filtered[filter]).toMatchObject({ requested: 600, known: filter === 'awarded' ? 600 : 599, missingX: 0, missingY: filter === 'awarded' ? 0 : 1,
      distribution: { count: 600, min: subset[0], max: subset[599], q1: quantile(.25), median: quantile(.5), q3: quantile(.75) } });
    expect(result.filtered[filter].bins.reduce((n: number, b: any) => n + b.count, 0)).toBe(600);
    expect(result.filtered[filter].bins[0].high).toBe(quantile(.1));
  }
  expect(result.filteredEntitlement).toMatchObject({ requested: 600, known: 600 });
  expect(result.filteredEntitlement.bins[0].outcomes).toEqual([{ seats: 1, count: 600 }]);
  for (const filter of ['all', 'awarded', 'not-awarded']) {
    const included = Array.from({ length: 1201 }, (_, i) => i + 1).filter(i => i !== 3 && i !== 7 && (filter === 'all' || i <= 1200 && i % 2 === (filter === 'awarded' ? 1 : 0)));
    const expected = new Map<number | null, number>();
    for (const simulation of included) {
      const value = [5, 9, 13].includes(simulation) ? null : simulation === 11 ? 3 : simulation === 17 ? 7 : simulation % 8;
      expected.set(value, (expected.get(value) ?? 0) + 1);
    }
    const stats = result.lastPositions[filter];
    expect(stats).toMatchObject({ descriptor: { college: 'paired-y' }, requested: filter === 'all' ? 1201 : 600,
      known: included.length - (expected.get(null) ?? 0), missingY: expected.get(null) ?? 0, yMax: filter === 'not-awarded' ? 6 : 7,
      distribution: { count: included.length, min: 50, max: 50 } });
    for (const [seats, count] of expected) expect(stats.bins.flatMap((b: any) => b.outcomes).filter((o: any) => o.seats === seats).reduce((n: number, o: any) => n + o.count, 0)).toBe(count);
  }
  expect(result.constituency).toMatchObject({ requested: 1201, known: 1199, missingX: 1, missingY: 1, yMax: 4 });
  expect(result.ordinary).toMatchObject({ requested: 1201, known: 1199, missingX: 1, missingY: 1, yMax: 2 });
  expect(result.invalidConstituencyPositionDenied).toBe(true); expect(result.invalidCollegeScopeDenied).toBe(true);
  expect(result.noSlate.unavailableReason).toContain('nessuna evidenza');
  expect(result.invalidLastPositionDenied).toBe(true);
  expect(result.pages.map((p: any) => p.length)).toEqual([256, 256, 256, 256, 177]);
  expect(result.pages.at(-1).last).toBe(1201);
  expect(result.foreignDenied).toBe(true); expect(result.archiveUnchanged).toBe(true); expect(result.removed).toBe(true);
  expect(result.cacheFailure).toBe(true); expect(result.canonicalRetained).toBe(true); expect(result.partialCacheRemoved).toBe(true); expect(result.rebuiltKnown).toBe(1201);
});

test('position probabilities and the last-position spinogram use local ranked evidence across filters and sparse result tables', async ({ page }) => {
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  const archive = refinementResult(scenario);
  const positions = archive.result.tables.find(t => t.name === positionTable)!;
  const selected = (row: unknown[]) => row[positions.columns.indexOf('Chamber')] === 'camera' && row[positions.columns.indexOf('List')] === 'constructed-1' && row[positions.columns.indexOf('College')] === 'college-1';
  positions.rows = positions.rows.filter(row => !(selected(row) && row[0] === 9));
  for (const row of positions.rows.filter(selected)) {
    const simulation = Number(row[0]), last = simulation % 4;
    positionColumns.forEach((column, i) => { row[positions.columns.indexOf(column)] = simulation === 5 ? i === 0 ? 1 : i === 6 ? null : 0 : Number(i + 1 === last); });
  }
  const localTable = archive.result.tables.find(t => t.name === 'Reform college series v1')!;
  for (const row of localTable.rows) if (row[localTable.columns.indexOf('College')] === 'college-1' && row[localTable.columns.indexOf('Owner')] === 'list:constructed-1') {
    row[localTable.columns.indexOf('Vote share %')] = row[0] === 7 ? null : Number(row[0]);
  }
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  const importArchive = async (payload: typeof archive, name: string) => {
    const results = page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true });
    const previous = await results.count() ? await results.inputValue() : null;
    await seedPresentationSession(page, currentArchive(payload, await currentBrowserSession()));
    if (previous !== null) await expect(results).not.toHaveValue(previous, {timeout:30000});
    await expect(page.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi', exact: true })).toBeVisible();
  };
  await importArchive(archive, 'positions.json');
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  const probabilities = statistics.getByRole('region', { name: 'Probabilità di elezione', exact: true });
  await probabilities.locator('summary').click();
  const cells = probabilities.getByRole('table').locator('tbody tr').first().locator('td');
  await expect(cells.nth(0)).toHaveText('≥ 66,7%', { timeout: 30000 });
  await expect(cells.nth(1)).toHaveText('≥ 50%');
  await expect(cells.nth(0)).toHaveAttribute('title', /8 simulazioni con elezione confermata/);
  const metric = probabilities.getByLabel('Metrica delle probabilità');
  await metric.selectOption('capolista-bonus');
  const conditional = probabilities.getByRole('table').locator('tbody tr').first().locator('td');
  await expect(conditional.nth(0)).toHaveText('6');
  await expect(conditional.nth(1)).toHaveText('1');
  await expect(conditional.nth(2)).toHaveText('50%');
  const emptyGroup = probabilities.getByRole('table').locator('tbody tr').nth(1).locator('td');
  await expect(emptyGroup.nth(0)).toHaveText('0');
  await expect(emptyGroup.nth(2)).toHaveText('n.d.');
  await metric.selectOption('capolista-no-bonus');
  await expect(conditional.nth(0)).toHaveText('5');
  await expect(conditional.nth(1)).toHaveText('1');
  await expect(conditional.nth(2)).toHaveText('100%');
  await expect(conditional.nth(3)).toHaveText('≥ 60%');
  await metric.selectOption('all');
  await expect(cells.nth(0)).toHaveText('≥ 66,7%');
  const local = statistics.getByRole('region', { name: 'Eletti per collegio o circoscrizione', exact: true });
  await local.locator(':scope > summary').click();
  await local.getByLabel('Misura del collegio').selectOption('last-position');
  const panel = local.locator('.series-panel');
  await panel.scrollIntoViewIfNeeded();
  await expect(panel.getByRole('region', { name: /^Ultima posizione eletta ·/ })).toBeVisible();
  await expect(panel).toContainText('9/12 coppie note · 2 esiti ignoti con percentuale nota · 1 percentuali non disponibili');
  await panel.locator('.spine-panel-button').click();
  await expect(page.getByRole('dialog')).toContainText('Ultima posizione eletta');
  await page.keyboard.press('Escape');
  const filter = local.getByRole('combobox', { name: 'Simulazioni del collegio', exact: true });
  await filter.selectOption('awarded');
  await expect(panel).toContainText('5/6 coppie note');
  await filter.selectOption('not-awarded');
  await expect(panel).toContainText('3/5 coppie note · 1 esiti ignoti con percentuale nota · 1 percentuali non disponibili');
  await filter.selectOption('all');
  await expect(local.locator('input')).toHaveCount(0);
  await expect(local.locator('.advanced-share')).toHaveCount(0);
  await filter.selectOption('awarded');
  await local.getByLabel('Misura del collegio').selectOption('elected');
  await expect(panel).toContainText('6/6 coppie note');
  // The table exists, but this college/list has no candidate-slate evidence.
  positions.rows = positions.rows.filter(row => !selected(row));
  await importArchive(archive, 'no-slate.json');
  await local.locator(':scope > summary').click();
  await local.getByLabel('Misura del collegio').selectOption('last-position');
  await panel.scrollIntoViewIfNeeded();
  await expect(panel).toContainText('nessuna evidenza di una lista di candidati');
  await expect(panel.locator('.spine-plot')).toHaveCount(0);
  await importArchive(statisticalResult(scenario, 12), 'old-positions.json');
  await local.locator(':scope > summary').click();
  await local.getByLabel('Misura del collegio').selectOption('last-position');
  await panel.scrollIntoViewIfNeeded();
  await expect(panel).toContainText('Dati delle posizioni non disponibili nell’archivio');
  await expect(panel.locator('.spine-plot')).toHaveCount(0);
  expect(errors).toEqual([]);
});

test('college spinogram filters joint bonus decisions and reports plotted simulations, missing values and empty subsets', async ({ page }) => {
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  const archive = refinementResult(scenario), localTable = archive.result.tables.find(t => t.name === 'Reform college series v1')!;
  for (const row of localTable.rows) {
    const simulation = Number(row[localTable.columns.indexOf('Simulation')]);
    row[localTable.columns.indexOf('Vote share %')] = simulation === 7 ? null : simulation;
    row[localTable.columns.indexOf('Elected')] = simulation === 2 ? null : simulation % 3;
  }
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  await seedPresentationSession(page, currentArchive(archive, await currentBrowserSession()));
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  const local = statistics.getByRole('region', { name: 'Eletti per collegio o circoscrizione', exact: true });
  await local.locator(':scope > summary').click();
  const filter = local.getByRole('combobox', { name: 'Simulazioni del collegio', exact: true });
  const panel = local.locator('.series-panel');
  await panel.scrollIntoViewIfNeeded();
  await expect(filter).toHaveValue('all');
  await expect(panel).toContainText('Simulazioni nel grafico: 11 · Simulazioni selezionate: 12');
  await expect(panel).toContainText('10/12 coppie note · 1 esiti ignoti con percentuale nota · 1 percentuali non disponibili');
  await filter.selectOption('awarded');
  await expect(panel).toContainText('Simulazioni nel grafico: 6 · Simulazioni selezionate: 6');
  await expect(panel).toContainText('5/6 coppie note');
  await expect(panel.locator('.spine-plot')).toHaveCount(1);
  await local.getByLabel('Misura del collegio').selectOption('entitled');
  await expect(filter).toHaveValue('awarded');
  await expect(panel).toContainText('6/6 coppie note');
  await filter.selectOption('not-awarded');
  await expect(panel).toContainText('Simulazioni nel grafico: 4 · Simulazioni selezionate: 5');
  await expect(panel).toContainText('4/5 coppie note · 0 esiti ignoti con percentuale nota · 1 percentuali non disponibili');
  await local.getByLabel('Ramo del collegio').selectOption('senato');
  await local.getByLabel('Lista del collegio').selectOption('list:constructed-2');
  await local.getByRole('combobox', { name: 'Collegio del grafico', exact: true }).selectOption('college-2');
  await expect(filter).toHaveValue('not-awarded');
  await expect(panel).toContainText('Simulazioni nel grafico: 4 · Simulazioni selezionate: 5');
  await filter.selectOption('all');
  await expect(panel).toContainText('Simulazioni nel grafico: 11 · Simulazioni selezionate: 12');
  await page.setViewportSize({ width: 390, height: 844 });
  await filter.scrollIntoViewIfNeeded();
  expect(await filter.evaluate(e => e.getBoundingClientRect().right)).toBeLessThanOrEqual(390);
  await local.screenshot({ path: 'test-results/reform-college-bonus-filter-mobile.png' });
  // An older archive with no bonus decision cannot establish either subset.
  const previousResult = await page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true }).inputValue();
  await seedPresentationSession(page, currentArchive(statisticalResult(scenario, 12), await currentBrowserSession()));
  await expect(page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true })).not.toHaveValue(previousResult);
  await expect(statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi' })).toBeVisible();
  await local.locator(':scope > summary').click();
  for (const value of ['awarded', 'not-awarded']) {
    await filter.selectOption(value);
    await panel.scrollIntoViewIfNeeded();
    await expect(panel).toContainText('Simulazioni nel grafico: 0 · Simulazioni selezionate: 0');
    await expect(panel).toContainText('Nessun dato disponibile per il filtro selezionato.');
    await expect(panel.locator('.spine-plot')).toHaveCount(0);
  }
  await filter.selectOption('all');
  await expect(panel).toContainText('Simulazioni nel grafico: 12 · Simulazioni selezionate: 12');
  expect(errors).toEqual([]);
});

test('territorial spinogram switches geography, measures, categories and grouping without search or alternative axes', async ({ page }) => {
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  await seedPresentationSession(page, currentArchive(constituencyResult(scenario), await currentBrowserSession()));
  const local = page.getByLabel('Statistiche riforma', { exact: true }).getByRole('region', { name: 'Eletti per collegio o circoscrizione', exact: true });
  await local.locator(':scope > summary').click();
  const panel = local.locator('.series-panel');
  await local.getByLabel('Lista del collegio').selectOption('list:constructed-2');
  await local.getByRole('combobox', { name: 'Collegio del grafico', exact: true }).selectOption('college-2');
  await expect(local.getByLabel('Lista del collegio')).toHaveValue('list:constructed-2');
  await local.getByLabel('Misura del collegio').selectOption('last-position');
  await local.getByLabel('Livello territoriale').selectOption('constituency');
  const measure = local.getByLabel('Misura della circoscrizione');
  await expect(measure).toHaveValue('elected');
  await expect(measure.locator('option[value="last-position"]')).toHaveAttribute('disabled', '');
  await expect(local.getByLabel('Lista della circoscrizione')).toHaveValue('list:constructed-2');
  await local.getByLabel('Lista della circoscrizione').selectOption('list:constructed-1');
  // Selecting a territorial measure starts its query even below the viewport.
  await expect(panel).toContainText('Simulazioni nel grafico: 11 · Simulazioni selezionate: 12');
  await panel.scrollIntoViewIfNeeded();
  await expect(panel).toContainText('10/12 coppie note · 1 esiti ignoti con percentuale nota · 1 percentuali non disponibili');
  await expect(local.getByLabel('Seggi inclusi')).toHaveValue('ordinary-and-bonus');
  await panel.getByRole('button').click();
  await expect(page.getByRole('dialog')).toContainText('Eletti ordinari + premio');
  await page.keyboard.press('Escape');
  await local.getByLabel('Seggi inclusi').selectOption('ordinary');
  await expect(panel.getByRole('region', { name: 'Eletti ordinari · camera · camera list 1 · Nord', exact: true })).toBeVisible();
  await expect(panel.locator('.spine-cell').filter({ hasText: /^[34]$/ })).toHaveCount(0);
  await expect(panel).toContainText('10/12 coppie note');
  await local.getByLabel('Simulazioni della circoscrizione').selectOption('awarded');
  await expect(panel).toContainText('5/6 coppie note');
  await measure.selectOption('entitled');
  await expect(local.getByLabel('Seggi inclusi')).toBeDisabled();
  await expect(panel).toContainText('6/6 coppie note');
  await measure.selectOption('elected');
  await expect(local.getByLabel('Seggi inclusi')).toHaveValue('ordinary');
  await local.getByLabel('Circoscrizione del grafico').selectOption('south');
  await expect(local.getByLabel('Lista della circoscrizione')).toHaveValue('list:constructed-1');
  await expect(panel.getByRole('region', { name: 'Eletti ordinari · camera · camera list 1 · Sud', exact: true })).toContainText('Percentuale sui voti validi');
  await local.getByLabel('Raggruppamento della circoscrizione').selectOption('subject');
  await expect(local.getByLabel('Coalizione / lista singola della circoscrizione')).toHaveValue('coalition:constructed');
  await expect(panel).toContainText('5/6 coppie note');
  await local.getByLabel('Ramo della circoscrizione').selectOption('senato');
  await expect(panel.getByRole('img', { name: 'senato · Coalizione test · Sud', exact: true })).toBeVisible();
  await local.locator(':scope > summary').click();
  await expect(panel).toHaveCount(0);
  await local.locator(':scope > summary').click();
  await expect(local.getByLabel('Livello territoriale')).toHaveValue('constituency');
  await expect(local.getByLabel('Ramo della circoscrizione')).toHaveValue('senato');
  await expect(local.getByLabel('Circoscrizione del grafico')).toHaveValue('south');
  await expect(local.getByLabel('Raggruppamento della circoscrizione')).toHaveValue('subject');
  await expect(local.getByLabel('Seggi inclusi')).toHaveValue('ordinary');
  await expect(local.getByLabel('Simulazioni della circoscrizione')).toHaveValue('awarded');
  await panel.scrollIntoViewIfNeeded();
  await expect(panel).toContainText('5/6 coppie note');
  await expect(local.locator('input')).toHaveCount(0);
  await expect(local.locator('.advanced-share')).toHaveCount(0);
  await expect(panel.locator('details')).toHaveCount(0);
  await page.setViewportSize({ width: 390, height: 844 });
  for (const control of await local.getByRole('combobox').all()) {
    await control.scrollIntoViewIfNeeded();
    expect(await control.evaluate(e => e.getBoundingClientRect().right)).toBeLessThanOrEqual(390);
  }
  await local.screenshot({ path: 'test-results/reform-constituency-mobile.png' });
  await local.getByLabel('Livello territoriale').selectOption('college');
  await expect(local.getByLabel('Misura del collegio').locator('option[value="last-position"]')).not.toHaveAttribute('disabled');
  await expect(local.locator('input')).toHaveCount(0);
  expect(errors).toEqual([]);
});

test('sparse result tables reconstruct constituency observations solely from saved evidence or report unavailability', async ({ page }) => {
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  const archive = archivedConstituencyResult(scenario);
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  const local = page.getByLabel('Statistiche riforma', { exact: true }).getByRole('region', { name: 'Eletti per collegio o circoscrizione', exact: true });
  for (const sufficient of [true, false]) {
    if (!sufficient) archive.result.tables = archive.result.tables.filter(t => t.name !== 'Candidate outcomes (conditional)');
    const results = page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true });
    const previous = await results.count() ? await results.inputValue() : null;
    await seedPresentationSession(page, currentArchive(archive, await currentBrowserSession()));
    if (previous !== null) await expect(results).not.toHaveValue(previous, {timeout:30000});
    await local.locator(':scope > summary').click();
    await local.getByLabel('Livello territoriale').selectOption('constituency');
    if (!sufficient) {
      await expect(local).toContainText('Dati per circoscrizione non disponibili');
      await expect(local.locator('.spine-plot')).toHaveCount(0);
      continue;
    }
    await expect(local.getByLabel('Circoscrizione del grafico')).toContainText('Circoscrizione salvata');
    const panel = local.locator('.series-panel'); await panel.scrollIntoViewIfNeeded();
    await expect(panel).toContainText('12/12 coppie note');
    await expect(panel.locator('.spine-axis')).toContainText('46%');
    await expect(panel.locator('.spine-cell')).toHaveText('2');
    await local.getByLabel('Seggi inclusi').selectOption('ordinary');
    await expect(panel.locator('.spine-cell')).toHaveText('1');
  }
});

test('reform chart families render all available points lazily and keep sparse result tables readable', async ({ page }) => {
  test.setTimeout(90000);
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario, archive = statisticalResult(scenario);
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  await seedPresentationSession(page, currentArchive(archive, await currentBrowserSession()));
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  await expect(statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi' })).toBeVisible({ timeout: 30000 });
  await expect(statistics).toContainText('1201/1201');
  await expect(statistics.getByRole('region', { name: 'Percentuali simulate per lista', exact: true })).toBeVisible({ timeout: 30000 });
  const scatter = statistics.getByRole('region', { name: 'Eletti e percentuali', exact: true });
  expect(await scatter.locator('canvas').count()).toBe(0);
  await scatter.locator('summary').click();
  const canvas = scatter.locator('canvas'); await canvas.scrollIntoViewIfNeeded();
  await expect(canvas).toHaveAttribute('data-complete', 'true'); await expect(canvas).toHaveAttribute('data-points', '1200');
  await expect(scatter).toContainText('1 esiti ignoti');
  await scatter.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
  await expect(canvas).toHaveAttribute('data-complete', 'true');
  await expect(canvas).toHaveAttribute('data-points', '1200');
  await scatter.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
  await expect(canvas).toHaveCount(0);
  await expect(scatter).toContainText('Nessuna percentuale disponibile');
  await scatter.locator('summary').click(); await expect(scatter.getByRole('combobox')).toHaveCount(0);
  const spines = statistics.getByRole('region', { name: 'Spinogrammi degli eletti', exact: true });
  await spines.locator(':scope > summary').click();
  await spines.locator('.series-panel').scrollIntoViewIfNeeded();
  await expect(spines.getByText('?', { exact: true })).toBeVisible();
  await expect(spines.locator('details')).toHaveCount(0);
  const enlarge = spines.getByRole('button').first();
  const dialog = page.getByRole('dialog');
  const close = dialog.getByRole('button', { name: 'Chiudi' });
  await enlarge.press('Enter');
  await expect(close).toBeFocused();
  expect(await dialog.evaluate(element => element.matches(':modal'))).toBe(true);
  await page.keyboard.press('Escape');
  await expect(dialog).toBeHidden();
  await expect(enlarge).toBeFocused();
  await enlarge.click();
  await close.click();
  await expect(dialog).toBeHidden();
  await expect(enlarge).toBeFocused();
  await enlarge.click();
  await expect(dialog).toBeVisible();
  await page.mouse.click(2, 2);
  await expect(dialog).toBeHidden();
  await expect(enlarge).toBeFocused();
  await statistics.getByText('Eletti per collegio o circoscrizione', { exact: true }).click();
  await page.getByRole('combobox', { name: 'Collegio del grafico', exact: true }).selectOption({ label: 'Collegio di prova 2' });
  await page.getByRole('combobox', { name: 'Misura del collegio', exact: true }).selectOption('entitled');
  await statistics.locator('.series-panel').last().scrollIntoViewIfNeeded();
  await expect(statistics.locator('.series-panel').last()).toContainText('1201/1201 coppie note');
  await statistics.getByText('Tabella riepilogativa degli eletti e delle percentuali', { exact: true }).click();
  const summary = statistics.getByRole('table', { name: 'Eletti e percentuali medi per lista' });
  await expect(summary.getByRole('columnheader')).toHaveText([
    'Ramo', 'Lista', 'Richieste', 'Percentuali note', 'Esiti noti', 'Percentuale media %',
    'Eletti medi', 'Eletti ordinari medi', 'Eletti premio medi',
    'Eletti uninominali speciali medi', 'Eletti proporzionali TAA medi',
  ]);
  // One partial outcome retains confirmed seats: averages use all 1201 requests
  // and display lower bounds, while the fully observed vote mean stays exact.
  await expect(summary.locator('tbody tr')).toHaveCount(1);
  await expect(summary.locator('tbody td')).toHaveText([
    'camera', scenario.lists.camera[0].name, '1201', '1201', '1200', '4,97',
    '≥ 4', '≥ 4', '≥ 0', '≥ 0', '≥ 0',
  ]);
  await page.screenshot({ path: 'test-results/reform-statistics.png', fullPage: true });
  await page.setViewportSize({ width: 390, height: 844 });
  const localControl = page.getByRole('combobox', { name: 'Collegio del grafico', exact: true });
  await localControl.scrollIntoViewIfNeeded();
  expect(await localControl.evaluate(e => e.getBoundingClientRect().right)).toBeLessThanOrEqual(390);
  expect(await statistics.evaluate(e => e.scrollWidth)).toBeLessThanOrEqual(await statistics.evaluate(e => e.clientWidth));
  await statistics.screenshot({ path: 'test-results/reform-statistics-mobile.png' });
  const old = structuredClone(archive); old.result.tables = old.result.tables.filter(t => !t.name.includes('series v1'));
  const previous = await page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true }).inputValue();
  await seedPresentationSession(page, currentArchive(old, await currentBrowserSession()));
  await expect(page.getByRole('combobox', { name: 'Sessione dei risultati', exact: true })).not.toHaveValue(previous, {timeout:30000});
  await expect(statistics).toContainText('Archivio precedente', { timeout: 30000 });
  await statistics.getByText('Probabilità di elezione', { exact: true }).click();
  await expect(statistics).toContainText('Dati delle posizioni non disponibili');
  await statistics.getByText('Eletti per collegio o circoscrizione', { exact: true }).click();
  await expect(statistics).toContainText('Dati locali non disponibili');
  expect(errors).toEqual([]);
});

test('reform selectors display one chart per family and replace the selected data', async ({ page }) => {
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  await seedPresentationSession(page, currentArchive(multipleSeriesResult(scenario), await currentBrowserSession()));
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  const means = statistics.locator('.paired-bars');
  const meanSection = statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi', exact: true });
  await expect(meanSection).toHaveJSProperty('open', false);
  await expect(means).toBeHidden();
  await meanSection.locator(':scope > summary').click();
  await expect(means).toBeVisible();
  await expect(means).toHaveCount(1);
  await expect(means.locator('.row')).toHaveCount(2);
  await expect(means).toContainText('camera list 1');
  await statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi' }).getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
  await expect(means).toHaveCount(1);
  await expect(means).toContainText('senato list 1');
  await expect(means).not.toContainText('camera list');

  const boxes = statistics.locator('details[aria-label="Percentuali simulate per lista"]');
  await boxes.locator(':scope > summary').click();
  await expect(boxes.locator('.boxplot-panel')).toHaveCount(1);
  await expect(boxes.locator('.boxplot-row')).toHaveCount(2);
  await expect(boxes).toContainText('camera list 1');
  await statistics.getByRole('combobox', { name: 'Ramo dei boxplot', exact: true }).selectOption('senato');
  await expect(boxes.locator('.boxplot-panel')).toHaveCount(1);
  await expect(boxes).toContainText('senato list 1');
  await expect(boxes).not.toContainText('camera list');

  await expect(statistics.getByRole('region', { name: 'Eletti e percentuali per coalizione', exact: true })).toHaveCount(0);
  for (const family of ['Eletti e percentuali', 'Spinogrammi degli eletti']) {
    const region = statistics.getByRole('region', { name: family, exact: true });
    await expect(region.locator('.series-panel')).toHaveCount(0);
    await region.locator(':scope > summary').click();
    for (const chamber of ['camera', 'senato']) for (const kind of ['list', 'subject']) {
      await region.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption(chamber);
      await region.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption(kind);
      const entity = region.getByRole('combobox', { name: kind === 'list' ? 'Lista' : 'Coalizione / lista singola', exact: true });
      await expect(entity.locator('option')).toHaveCount(2);
      for (const number of [2, 1]) {
        const name = `${chamber} ${kind} ${number}`;
        await entity.selectOption({ label: name });
        const panel = region.locator('.series-panel');
        await expect(panel).toHaveCount(1);
        await expect(panel).toHaveAttribute('aria-label', `${chamber} · ${name}`);
        await panel.scrollIntoViewIfNeeded();
        const unknown = (chamber === 'camera' ? 0 : 4) + (kind === 'list' ? 0 : 2) + number - 1;
        await expect(panel).toContainText(`${12 - unknown}/12 coppie note`);
        if (family === 'Eletti e percentuali') {
          const canvas = panel.locator('canvas');
          await expect(canvas).toHaveCount(1);
          await expect(canvas).toHaveAttribute('data-complete', 'true');
          await expect(canvas).toHaveAttribute('data-points', String(12 - unknown));
        } else await expect(panel.locator('.spine-plot')).toHaveCount(1);
      }
    }
    await region.locator(':scope > summary').click();
    await expect(region.locator('.series-panel')).toHaveCount(0);
  }
  await page.setViewportSize({ width: 390, height: 844 });
  const scatter = statistics.getByRole('region', { name: 'Eletti e percentuali', exact: true });
  await scatter.locator(':scope > summary').click();
  for (const control of await scatter.getByRole('combobox').all()) {
    expect(await control.evaluate(e => e.getBoundingClientRect().right)).toBeLessThanOrEqual(390);
  }
  expect(await statistics.evaluate(e => e.scrollWidth)).toBeLessThanOrEqual(await statistics.evaluate(e => e.clientWidth));
  await scatter.screenshot({ path: 'test-results/reform-chart-selectors-mobile.png' });
  expect(errors).toEqual([]);
});


test('refinements preserve probabilities, coalition data, bonus decisions, local selections and compact feedback', async ({ page }) => {
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  const scenario = (await currentBrowserSession()).scenario as unknown as ReformGenerationScenario;
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await page.getByLabel('Legge elettorale').selectOption(scenario.algorithmId);
  await seedPresentationSession(page, currentArchive(refinementResult(scenario), await currentBrowserSession()));
  const statistics = page.getByLabel('Statistiche riforma', { exact: true });
  await statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi', exact: true }).locator(':scope > summary').click();
  await expect(statistics.locator('.paired-bars')).toBeVisible();
  await statistics.getByRole('region', { name: 'Eletti medi e percentuali sui voti validi' }).getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
  await expect(statistics.locator('.paired-bars')).toContainText('camera subject 1');
  await statistics.getByRole('region', { name: 'Percentuali simulate per lista', exact: true }).locator(':scope > summary').click();
  await statistics.getByLabel('Raggruppamento dei boxplot').selectOption('subject');
  const boxes = statistics.locator('details[aria-label="Percentuali simulate per coalizione / lista singola"]');
  await expect(boxes).toContainText('camera subject 2');
  await statistics.getByLabel('Ramo dei boxplot').selectOption('senato');
  await expect(boxes).toContainText('senato subject 2');
  await expect(boxes.locator('.boxplot-panel')).toHaveCount(1);
  const bonus = statistics.getByRole('region', { name: 'Vincitori del premio', exact: true });
  await expect(bonus.locator('.bonus-row')).toHaveCount(2);
  await expect(bonus.locator('.bonus-row').first()).toContainText('≥ 25%');
  const probabilities = statistics.getByRole('region', { name: 'Probabilità di elezione', exact: true });
  await probabilities.locator('summary').click();
  const table = probabilities.getByRole('table');
  await expect(table.locator('thead th')).toHaveCount(8);
  await expect(table.locator('tbody tr')).toHaveCount(2);
  await expect(table.locator('tbody tr').first()).toContainText('50%');
  await expect(table.locator('tbody tr').first()).toContainText('≥ 33,3%');
  await expect(table.locator('tbody tr').first()).toContainText('—');
  await probabilities.getByLabel('Lista delle probabilità').selectOption('list:constructed-2');
  await expect(table.locator('tbody tr')).toHaveCount(3);
  await probabilities.getByLabel('Ramo delle probabilità').selectOption('senato');
  await expect(table.locator('tbody tr').first()).toContainText('100%');
  const local = statistics.getByRole('region', { name: 'Eletti per collegio o circoscrizione', exact: true });
  await local.locator(':scope > summary').click();
  const list = local.getByLabel('Lista del collegio');
  await list.selectOption('list:constructed-2');
  await local.getByRole('combobox', { name: 'Collegio del grafico', exact: true }).selectOption('college-2');
  await expect(list).toHaveValue('list:constructed-2');
  await list.selectOption('list:constructed-1');
  await local.getByRole('combobox', { name: 'Collegio del grafico', exact: true }).selectOption('college-3');
  await expect(list).toHaveValue('list:constructed-2');
  await local.getByLabel('Ramo del collegio').selectOption('senato');
  await expect(list).toHaveValue('list:constructed-2');
  const single = page.getByRole('region', { name: 'Seggi della singola simulazione', exact: true });
  const singleChart = single.getByRole('figure', { name: 'Seggi per categoria e titolare', exact: true });
  const parliament = statistics.getByRole('region', { name: 'Parlamento', exact: true });
  await expect(parliament.getByRole('figure')).toBeVisible();
  await expect(singleChart).toHaveCount(0);
  await single.locator(':scope > summary').click();
  await expect(singleChart).toBeVisible();
  await single.locator(':scope > summary').click();
  await expect(singleChart).toHaveCount(0);
  await expect(parliament.getByRole('figure')).toBeVisible();
  await page.getByLabel('Carica scenario', {exact:true}).setInputFiles({name:'invalid.json',mimeType:'application/json',buffer:Buffer.from('{')});
  await expectStatusError(page, /Scenario non caricato/);
  await page.screenshot({ path: 'test-results/reform-refinements-desktop.png', fullPage: true });
  await page.setViewportSize({ width: 390, height: 844 });
  await probabilities.scrollIntoViewIfNeeded();
  expect(await statistics.evaluate(e => e.scrollWidth)).toBeLessThanOrEqual(await statistics.evaluate(e => e.clientWidth));
  await page.screenshot({ path: 'test-results/reform-refinements-mobile.png', fullPage: true });
  expect(errors).toEqual([]);
});
