import { test, expect, type Page } from '@playwright/test';
import { build } from 'vite';
import { svelte } from '@sveltejs/vite-plugin-svelte';
import { fileURLToPath } from 'node:url';
import { writeFile } from 'node:fs/promises';
async function routeComposerHarness(page: Page, fixture: string) {
    const bundle = await build({ configFile: false, plugins: [svelte({ compilerOptions: { experimental: { async: true } } })], resolve: { conditions: ['browser'], alias: { $lib: fileURLToPath(new URL('../../src/lib', import.meta.url)) } }, logLevel: 'error', build: { write: false, minify: false, lib: { entry: fileURLToPath(new URL(`../fixtures/${fixture}`, import.meta.url)), formats: ['es'] } } });
    let js = '', css = '';
    for (const output of Array.isArray(bundle) ? bundle : [bundle])
        if ('output' in output)
            for (const asset of output.output) {
                if (asset.type === 'chunk' && asset.isEntry)
                    js = asset.code;
                if (asset.type === 'asset' && asset.fileName.endsWith('.css'))
                    css += String(asset.source);
            }
    await page.route('**/majority-harness.js', route => route.fulfill({ contentType: 'text/javascript', body: js }));
    await page.route(/\/majority-harness(?:\?.*)?$/, route => route.fulfill({ contentType: 'text/html', body: `<html lang="it"><head><style>body{margin:8px;font-family:sans-serif}*{box-sizing:border-box}${css}</style></head><body><script type="module" src="/majority-harness.js"></script></body></html>` }));
}

for (const reform of [false, true]) test(`single simulation: exact seats, majority nuclei and filters (${reform ? 'reform' : 'Rosatellum'})`, async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto(`/majority-harness${reform ? '?reform' : ''}`);
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const input = parliament.getByLabel('Simulazione (vuoto = tutte)', { exact: true });
    const summary = parliament.getByRole('group', { name: 'Statistiche della selezione', exact: true });
    const legend = () => parliament.getByRole('list', { name: 'Eletti per soggetto', exact: true });
    const selected = parliament.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    await parliament.getByRole('list', { name: 'Eletti medi per soggetto' }).getByRole('button', { name: 'Lista autonoma X', exact: true }).click();
    await input.fill('1');
    await expect(input).toBeFocused();
    await expect(legend().getByRole('button', { name: 'Lista autonoma X', exact: true })).toHaveAttribute('aria-pressed', 'true');
    await expect(summary.locator('text')).toHaveCount(2);
    await expect(summary.locator('text').first()).toContainText('eletti: 200');
    await expect(summary.locator('text').last()).toContainText('maggioranza: sì');
    await expect(selected).toContainText('Eletti: 200');
    await expect(selected).toContainText('Maggioranza contemporanea Camera–Senato: sì');
    await expect(parliament).not.toContainText(/mediana|eletti medi|probabilità|punti percentuali/i);
    await expect(parliament.getByText('Livelli di probabilità', { exact: true })).toHaveCount(0);
    await parliament.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(parliament).toContainText('Ricerca completata sui dati disponibili');
    const proposal = parliament.getByRole('article', { name: 'Lista autonoma X', exact: true });
    await expect(proposal).toContainText('Nucleo minimo di maggioranza');
    await proposal.getByText('Ruolo dei membri', { exact: true }).click();
    await expect(proposal).toContainText('Senza Lista autonoma X: no');
    await input.fill('2');
    await expect(summary.locator('text').first()).toContainText('eletti: 100');
    await expect(summary.locator('text').last()).toContainText('maggioranza: no');
    await expect(proposal).toHaveCount(0);
    await expect(parliament.locator('svg g[aria-label="Lista autonoma X"] .seat')).toHaveCount(100);
    await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
    await expect(summary.locator('text').first()).toContainText('eletti: 50');
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
    await expect(legend().getByRole('button', { name: 'Lista autonoma X', exact: true })).toHaveAttribute('aria-pressed', 'true');
    for (const invalid of ['0', '1001', '1.5']) {
        await input.fill(invalid);
        await expect(input).toHaveAttribute('aria-invalid', 'true');
        await expect(parliament.getByRole('alert')).toContainText('Inserisci un numero intero');
        await expect(parliament.getByRole('figure')).toHaveCount(0);
    }
    await input.fill('1');
    await expect(input).toHaveAttribute('aria-invalid', 'false');
    await expect(summary.locator('text').last()).toContainText('maggioranza: sì');
    await parliament.getByRole('button', { name: 'Svuota selezione' }).click();
    await expect(input).toHaveValue('1');
    await expect(summary).toHaveCount(0);
    await input.fill('');
    await expect(parliament.getByText('Livelli di probabilità', { exact: true })).toBeVisible();
    await expect(parliament.getByRole('list', { name: 'Eletti medi per soggetto', exact: true })).toBeVisible();
    await input.fill('1');
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('list');
    await legend().getByRole('button', { name: 'Lista con dati mancanti', exact: true }).click();
    await expect(selected).toContainText('Maggioranza: non determinabile');
    await expect(selected).toContainText('Eletti: n.d.');
    await expect(summary.locator('text').first()).toContainText('eletti: n.d.');
    await expect(summary.locator('text').last()).toContainText('maggioranza: n.d.');
    await input.fill('');
    await input.pressSequentially('417');
    await expect(input).toHaveValue('417');
    await expect(input).toBeFocused();
    await expect(parliament).toContainText('Eletti della simulazione 417');
    await expect(summary.locator('text').first()).toContainText('eletti: n.d.');
    await page.setViewportSize({ width: 360, height: 800 });
    expect(await parliament.evaluate(e => e.scrollWidth)).toBeLessThanOrEqual(await parliament.evaluate(e => e.clientWidth));
    await parliament.screenshot({ path: test.info().outputPath('single-simulation-mobile.png') });
});

test('single simulation: changing scope cancels the original search and rejects stale updates', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?progressive');
    const input = page.getByLabel('Simulazione (vuoto = tutte)', { exact: true });
    await page.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(page.getByRole('article').first()).toBeVisible();
    await expect(page.getByRole('button', { name: 'Interrompi ricerca' })).toBeVisible();
    await input.fill('2');
    await expect(page.getByRole('list', { name: 'Eletti per soggetto', exact: true })).toBeVisible();
    await expect(page.getByRole('article')).toHaveCount(0);
    await expect.poll(() => page.evaluate(() => (window as any).majorityCalls.filter((c: any) => c.action === 'statistics-majority-cancel').length)).toBe(1);
    await page.evaluate(() => (window as any).releaseMajoritySearch());
    await expect(page.getByText(/valutazioni\./)).toHaveCount(0);
    await page.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(page.getByRole('article').first()).toBeVisible();
    await input.fill('1');
    await expect(page.getByRole('list', { name: 'Eletti per soggetto', exact: true })).toBeVisible();
    await expect(page.getByRole('article')).toHaveCount(0);
    await expect.poll(() => page.evaluate(() => (window as any).majorityCalls.filter((c: any) => c.action === 'statistics-majority-cancel').length)).toBe(2);
});

test('parliament majority: central statistics share selection results across chambers and groups', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness');
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const summary = parliament.getByRole('group', { name: 'Statistiche della selezione', exact: true });
    const legend = parliament.getByRole('list', { name: 'Eletti medi per soggetto' });
    const button = (name: string) => legend.getByRole('button', { name, exact: true });
    const calls = () => page.evaluate(() => (window as any).majorityCalls.filter((c: any) => c.ids).length);
    await expect(summary).toHaveCount(0);
    await button('Lista A').click();
    await expect(summary.locator('text').nth(0)).toContainText('media: 120');
    await expect(summary.locator('text').nth(1)).toContainText('mediana: 120');
    await expect(summary.locator('text').nth(2)).toContainText('maggioranza: 0%');
    expect(await calls()).toBe(1);
    await button('Lista autonoma X').click();
    await expect(summary.locator('text').nth(0)).toContainText('media: 320');
    await expect(summary.locator('text').nth(1)).toContainText('mediana: 320');
    await expect(summary.locator('text').nth(2)).toContainText('maggioranza: 100%');
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'mixed');
    await expect(summary.locator('text').nth(0)).toContainText('media: 320');
    await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
    await expect(summary.locator('text').nth(0)).toContainText('media: 160');
    await expect(summary.locator('text').nth(1)).toContainText('mediana: 160');
    expect(await calls()).toBe(2);
    await parliament.screenshot({ path: test.info().outputPath('central-statistics-desktop.png') });
    await page.setViewportSize({ width: 360, height: 800 });
    await parliament.screenshot({ path: test.info().outputPath('central-statistics-mobile.png') });
    await page.getByRole('button', { name: 'Svuota selezione' }).click();
    await expect(summary).toHaveCount(0);
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('list');
    await button('Lista senza eletti').click();
    await expect(summary.locator('text').nth(0)).toContainText('media: 0');
    await expect(summary.locator('text').nth(1)).toContainText('mediana: 0');
    await button('Lista con dati mancanti').click();
    await expect(summary.locator('text').nth(0)).toContainText('media: ≥ 0');
    await expect(summary.locator('text').nth(1)).toContainText('mediana: n.d.');
    await expect(summary.locator('text').nth(2)).toContainText('maggioranza: n.d.');
    await button('Lista senza eletti').click();
    await expect(summary.locator('text').nth(0)).toContainText('media: n.d.');
});

test('parliament majority: dots, partial coalitions, current results, suggestions, mobile and keyboard', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness');
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const section = parliament.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    const legend = parliament.getByRole('list', { name: 'Eletti medi per soggetto' });
    const button = (name: string) => legend.getByRole('button', { name, exact: true });
    const dots = (name: string) => parliament.locator(`svg g[aria-label="${name}"] .seat`);
    const clear = parliament.getByRole('button', { name: 'Svuota selezione', exact: true });
    await expect(section).toBeVisible();
    await expect(clear).toBeDisabled();
    await expect(clear.locator('..').getByRole('combobox', { name: 'Ramo', exact: true })).toBeVisible();
    await expect(section.getByRole('button', { name: 'Svuota selezione' })).toHaveCount(0);
    await expect(page.getByRole('checkbox', { name: 'Mantieni intere le coalizioni negli accordi con altri soggetti' })).toBeChecked();
    expect(await page.evaluate(() => (window as any).majorityCalls)).toEqual([{ action: 'statistics-majority' }]);
    await dots('Lista A').first().click();
    await expect(clear).toBeEnabled();
    await expect(button('Lista A')).toHaveAttribute('aria-pressed', 'true');
    const halo = parliament.locator('svg g[aria-label="Lista A"] .halo').first();
    await expect(halo).toHaveCSS('opacity', '1');
    await button('Lista autonoma X').click();
    await dots('Lista A').last().click();
    await expect(section).toContainText('Mediana dei seggi: 200 (1000/1000)');
    await expect(section).toContainText('Maggioranza contemporanea Camera–Senato: 100%');
    await expect(button('Lista A')).toHaveAttribute('aria-pressed', 'false');
    await page.getByRole('button', { name: 'Svuota selezione' }).click();
    await expect(clear).toBeDisabled();
    await button('Lista A').focus();
    await page.keyboard.press('Space');
    await expect(button('Lista A')).toBeFocused();
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'mixed');
    await expect(parliament.locator('svg g[aria-label="Coalizione C"]')).toHaveAttribute('data-selected', 'mixed');
    await dots('Coalizione C').first().click();
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'true');
    await expect(section).toContainText('Mediana dei seggi: 200 (1000/1000)');
    await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'true');
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('list');
    await expect(button('Uninominali di C')).toHaveAttribute('aria-pressed', 'true');
    await expect(dots('Lista A').first().locator('title')).toContainText('Lista A');
    await parliament.locator(':scope > summary').click();
    await parliament.locator(':scope > summary').click();
    await expect(button('Lista A')).toHaveAttribute('aria-pressed', 'true');
    expect(await parliament.locator('svg [tabindex="0"]').count()).toBe(0);
    await expect(dots('Lista senza eletti')).toHaveCount(0);
    await button('Lista senza eletti').focus();
    await page.keyboard.press('Enter');
    await expect(button('Lista senza eletti')).toHaveAttribute('aria-pressed', 'true');
    await expect(dots('Lista con dati mancanti')).toHaveCount(0);
    await expect(button('Lista con dati mancanti')).toContainText('n.d.');
    await page.getByRole('button', { name: 'Svuota selezione' }).click();
    await button('Lista con dati mancanti').click();
    await expect(section).toContainText('Esiti sconosciuti: 1000/1000');
    expect((await page.evaluate(() => (window as any).majorityCalls)).filter((c: any) => c.action === 'statistics-majority-suggestions')).toHaveLength(0);
    await page.getByRole('button', { name: 'Mostra combinazioni suggerite', exact: true }).click();
    const rows = section.getByRole('listitem');
    await expect(rows.first()).toContainText('Lista autonoma X');
    await rows.first().getByRole('button', { name: 'Usa questa combinazione' }).click();
    await expect(button('Lista autonoma X')).toHaveAttribute('aria-pressed', 'true');
    await expect(button('Lista A')).toHaveAttribute('aria-pressed', 'false');
    await expect(button('Lista con dati mancanti')).toHaveAttribute('aria-pressed', 'false');
    await parliament.screenshot({ path: test.info().outputPath('majority-desktop.png') });
    await page.setViewportSize({ width: 360, height: 800 });
    expect(await parliament.evaluate(el => el.scrollWidth <= el.clientWidth)).toBe(true);
    await page.screenshot({ path: test.info().outputPath('majority-mobile.png'), fullPage: true });
});

test('parliament majority: hover crosses gaps, switches groups and clears in the central semicircle', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness');
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const svg = parliament.locator('svg');
    const group = (name: string) => svg.locator(`g[aria-label="${name}"]`);
    const a = group('Lista A');
    const x = group('Lista autonoma X');
    const gap = async () => a.evaluate(node => {
        const circles = [...node.querySelectorAll<SVGCircleElement>('.seat')];
        let distance = Infinity, point = new DOMPoint();
        for (let i = 0; i < circles.length; i++) for (let j = i + 1; j < circles.length; j++) {
            const left = circles[i], right = circles[j];
            const d = Math.hypot(left.cx.baseVal.value - right.cx.baseVal.value, left.cy.baseVal.value - right.cy.baseVal.value);
            if (d < distance) {
                distance = d;
                point = new DOMPoint((left.cx.baseVal.value + right.cx.baseVal.value) / 2, (left.cy.baseVal.value + right.cy.baseVal.value) / 2);
            }
        }
        const screen = point.matrixTransform((node as SVGGraphicsElement).getScreenCTM()!);
        return { x: screen.x, y: screen.y };
    });
    for (const width of [1280, 360]) {
        await page.setViewportSize({ width, height: 900 });
        await svg.scrollIntoViewIfNeeded();
        await a.locator('.seat').first().hover();
        await expect(a).toHaveAttribute('data-hovered', 'true');
        const point = await gap();
        await page.mouse.move(point.x, point.y);
        expect(await page.evaluate(p => document.elementFromPoint(p.x, p.y)?.tagName.toLowerCase(), point)).toBe('svg');
        await expect(a).toHaveAttribute('data-hovered', 'true');
        await expect(a.locator('.seat').first()).toHaveCSS('stroke-width', '1px');
        await a.locator('.seat').last().hover();
        await expect(a).toHaveAttribute('data-hovered', 'true');
        await x.locator('.seat').first().hover();
        await expect(a).toHaveAttribute('data-hovered', 'false');
        await expect(x).toHaveAttribute('data-hovered', 'true');
        await svg.locator('path').hover();
        await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
        await page.mouse.move(point.x, point.y);
        await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
        await a.locator('.seat').first().hover();
        await page.mouse.move(0, 0);
        await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
    }
    await a.locator('.seat').first().click();
    await svg.locator('path').click();
    await expect(a).toHaveAttribute('aria-pressed', 'true');
    await expect(a.locator('.halo').first()).toHaveCSS('opacity', '1');
    await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
    await a.locator('.seat').first().hover();
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
    // Replacing a group under a stationary pointer can fire pointerenter for
    // the new coalition immediately. It must refer to the current view.
    await expect(group('Coalizione C')).toHaveAttribute('data-hovered', 'true');
    await svg.locator('path').hover();
    await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
    await group('Coalizione C').locator('.seat').first().hover();
    await parliament.getByRole('combobox', { name: 'Ramo', exact: true }).selectOption('senato');
    await svg.locator('path').hover();
    await expect(svg.locator('g[data-hovered=true]')).toHaveCount(0);
});

test('parliament majority: focus stays on dots without a group rectangle', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness');
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const group = parliament.locator('svg g[aria-label="Lista A"]');
    const seat = group.locator('.seat').first();
    const halo = group.locator('.halo').first();
    const legend = parliament.getByRole('list', { name: 'Eletti medi per soggetto' });
    const button = legend.getByRole('button', { name: 'Lista A', exact: true });
    await seat.click();
    await expect(group).toBeFocused();
    await expect(group).toHaveCSS('outline-style', 'none');
    await expect(halo).toHaveCSS('opacity', '1');
    await page.keyboard.press('Tab');
    await group.focus();
    expect(await group.evaluate(node => node.matches(':focus-visible'))).toBe(true);
    await expect(group).toHaveCSS('outline-style', 'none');
    await expect(seat).toHaveCSS('stroke-width', '2px');
    const focusColor = await seat.evaluate(node => getComputedStyle(node).stroke);
    expect(focusColor).not.toBe(await halo.evaluate(node => getComputedStyle(node).stroke));
    await page.keyboard.press('Enter');
    await expect(button).toHaveAttribute('aria-pressed', 'false');
    await expect(halo).toHaveCSS('opacity', '0');
    await button.focus();
    await expect(button).toBeFocused();
    await expect(button).toHaveCSS('outline-style', 'solid');
    await expect(button).toHaveCSS('outline-color', focusColor);
    await expect(seat).toHaveCSS('stroke', focusColor);
    await page.keyboard.press('Space');
    await expect(button).toHaveAttribute('aria-pressed', 'true');
    await parliament.screenshot({ path: test.info().outputPath('parliament-focus.png') });
});

test('parliament majority: reform affiliation groups, coalition removal, unaffiliated and a single chamber', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?reform&single');
    const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
    const legend = parliament.getByRole('list', { name: 'Eletti medi per soggetto' });
    const button = (name: string) => legend.getByRole('button', { name, exact: true });
    await expect(button('Lista A')).toBeVisible();
    await expect(parliament.getByRole('combobox', { name: 'Ramo', exact: true })).toHaveValue('senato');
    await expect(parliament.getByRole('combobox', { name: 'Ramo', exact: true }).getByRole('option')).toHaveCount(1);
    await button('Senza affiliazione dichiarata').click();
    await button('Lista A').click();
    await parliament.getByRole('combobox', { name: 'Raggruppamento', exact: true }).selectOption('subject');
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'mixed');
    await expect(button('Coalizione C')).toContainText('100');
    await button('Coalizione C').click();
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'true');
    await button('Coalizione C').click();
    await expect(button('Coalizione C')).toHaveAttribute('aria-pressed', 'false');
    await expect(button('Senza affiliazione dichiarata')).toHaveAttribute('aria-pressed', 'true');
    const composer = parliament.getByRole('region', { name: 'Maggioranza selezionata' });
    await expect(composer).toContainText('Mediana dei seggi: 1 (1000/1000)');
    await expect(composer).not.toContainText('Maggioranza contemporanea');
    await expect(composer).not.toContainText('Uninominali');
    await parliament.getByLabel('Simulazione (vuoto = tutte)', { exact: true }).fill('2');
    await expect(composer).toContainText('Eletti: 1');
    await expect(composer).toContainText('Maggioranza: no');
    await expect(composer).not.toContainText('Mediana');
    await expect(composer).not.toContainText('Camera');
});

test('parliament majority: catalogue, aggregation and suggestion failures stay local', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    for (const failure of ['catalogueError', 'resultError', 'suggestionsError']) {
        await page.goto(`/majority-harness?${failure}`);
        const parliament = page.getByRole('region', { name: 'Parlamento', exact: true });
        if (failure === 'resultError') await parliament.getByRole('list', { name: 'Eletti medi per soggetto' }).getByRole('button', { name: 'Lista A', exact: true }).click();
        if (failure === 'suggestionsError') await parliament.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
        await expect(parliament.getByRole('alert')).toContainText(failure === 'catalogueError' ? 'Impossibile caricare' : failure === 'resultError' ? 'Impossibile calcolare' : 'Ricerca non completata');
        await parliament.getByText('Dettagli dell’errore', { exact: true }).click();
        await expect(parliament.locator('pre')).toContainText('RESULT_SERVICE_ERROR');
        if (failure !== 'catalogueError') await expect(parliament.getByRole('figure')).toBeVisible();
    }
});

test('majority search: streams certified results, retains them on stop and completes on release', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    for (const stop of [true, false]) {
        await page.goto('/majority-harness?progressive');
        const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
        await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
        const cards = section.getByRole('article');
        await expect(cards.first()).toBeVisible();
        await expect(section.getByRole('status')).toContainText('elenco è ancora incompleto');
        await expect(section.getByLabel('Livelli di probabilità (%)', { exact: true })).toBeDisabled();
        if (stop) {
            await section.getByRole('button', { name: 'Interrompi ricerca' }).click();
            await expect(section.getByRole('status')).toContainText('Ricerca interrotta');
            await expect(cards.first()).toBeVisible();
            await cards.first().getByRole('button', { name: 'Usa questa combinazione' }).click();
            await expect(page.getByRole('list', { name: 'Eletti medi per soggetto' }).getByRole('button', { name: 'Lista autonoma X', exact: true })).toHaveAttribute('aria-pressed', 'true');
        } else {
            await page.evaluate(() => (window as any).releaseMajoritySearch());
            await expect(section.getByRole('status')).toContainText('Ricerca completata');
            await expect(cards).toHaveCount(2);
        }
    }
});

test('majority search: groups reinforcements, explains pivotal members and validates levels', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?families');
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    await section.getByText('Livelli di probabilità', { exact: true }).click();
    const levels = section.getByLabel('Livelli di probabilità (%)', { exact: true });
    await levels.fill('0');
    await expect(section.getByRole('alert')).toContainText('maggiori di 0');
    await expect(section.getByRole('button', { name: 'Mostra combinazioni suggerite' })).toBeDisabled();
    await levels.fill('50; 80; 95');
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('status')).toContainText('Ricerca completata');
    const families = section.getByRole('list', { name: 'Famiglie di maggioranze' });
    await expect(families.locator(':scope > li')).toHaveCount(1);
    await expect(section.getByRole('article', { name: 'Lista A', exact: true })).toContainText('50%');
    await section.getByText('Rinforzi utili (1)', { exact: true }).click();
    const reinforcement = section.getByRole('article', { name: 'Lista A + Uninominali di C', exact: true });
    await expect(reinforcement).toContainText('80%, 95%');
    await expect(reinforcement).toContainText('aumento della probabilità di 50 punti percentuali');
    await reinforcement.getByText('Ruolo dei membri', { exact: true }).click();
    await expect(reinforcement).toContainText('Senza Uninominali di C: 50%');
});

test('majority search: late failure retains certified proposals', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?lateError');
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('alert')).toContainText('Ricerca non completata');
    await expect(section.getByRole('article').first()).toBeVisible();
    await expect(section.getByRole('status')).toContainText('proposte già verificate restano disponibili');
});

test('majority search: reveals more families without limiting the search', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?many');
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('status')).toContainText('Ricerca completata');
    const families = section.getByRole('list', { name: 'Famiglie di maggioranze' });
    await expect(families.locator(':scope > li')).toHaveCount(10);
    await section.getByRole('button', { name: /Mostra altre famiglie/ }).click();
    await expect(families.locator(':scope > li')).toHaveCount(20);
    await expect(section.getByRole('button', { name: /Mostra altre famiglie/ })).toBeVisible();
    expect(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)).toBe(true);
});

test('majority search: coalition constraint defaults on and can be disabled', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?coalitionConstraint');
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    const constraint = section.getByRole('checkbox', { name: 'Mantieni intere le coalizioni negli accordi con altri soggetti' });
    await expect(constraint).toBeChecked();
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('status')).toContainText('Ricerca completata');
    const mixed = section.getByRole('article', { name: 'Lista A + Lista autonoma X', exact: true });
    await expect(mixed).toHaveCount(0);
    await expect(section.getByRole('article', { name: 'Lista A + Uninominali di C', exact: true })).toBeVisible();
    await constraint.uncheck();
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('status')).toContainText('Ricerca completata');
    await expect(mixed).toBeVisible();
    await expect(mixed).toContainText('Coalizioni utilizzate in parte: Coalizione C');
});

test('majority search: 2000 shared reinforcements keep closed details out of the DOM', async ({ page }) => {
    await routeComposerHarness(page, 'majority-composer-harness.ts');
    await page.goto('/majority-harness?denseShared');
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    const started = Date.now();
    await section.getByRole('button', { name: 'Mostra combinazioni suggerite' }).click();
    await expect(section.getByRole('status')).toContainText('Ricerca completata');
    await expect(section.getByRole('status')).toContainText(/2\.?002 nuclei trovati/);
    const closedNodes = await section.locator('*').count();
    await expect(section.getByRole('article')).toHaveCount(2);
    await expect(section.locator('a')).toHaveCount(0);
    expect(closedNodes).toBeLessThan(250);
    await section.getByText('Rinforzi condivisi (2000)', { exact: true }).click();
    await expect(section.locator('a')).toHaveCount(10);
    await section.getByRole('button', { name: /Mostra altri rinforzi condivisi/ }).click();
    await expect(section.locator('a')).toHaveCount(20);
    await section.getByText('Rinforzi condivisi (2000)', { exact: true }).click();
    await expect(section.locator('a')).toHaveCount(0);
    await section.getByText('Rinforzi utili (2000)', { exact: true }).click();
    await expect(section.getByRole('article')).toHaveCount(12);
    const metrics = { proposals: 2002, closedNodes, expandedNodes: await section.locator('*').count(), elapsedMs: Date.now() - started };
    await writeFile(test.info().outputPath('majority-dense-ui.summary.json'), JSON.stringify(metrics, null, 2), 'utf8');
});
test('majority composer: session teardown cancels the original job and renders the next results', async ({ page }) => {
    await routeComposerHarness(page, 'majority-session-harness.ts');
    const errors: string[] = [];
    page.on('pageerror', error => errors.push(error.message));
    type Call = { action: string; via: string; resultId: string; owner: string; majorityJob?: string };
    const calls = () => page.evaluate(() => (window as unknown as { sessionCalls: Call[] }).sessionCalls);
    const section = page.getByRole('region', { name: 'Maggioranza selezionata', exact: true });
    for (const transition of ['clear', 'replace']) {
        for (const state of ['none', 'completed', 'pending']) {
            await test.step(`${transition}: ${state}`, async () => {
                errors.length = 0;
                await page.goto(`/majority-harness${state === 'pending' ? '?pending' : ''}`);
                await expect(section).toBeVisible();
                const selection = page.getByRole('list', { name: 'Eletti medi per soggetto' }).getByRole('button', { name: 'Lista di prova', exact: true });
                await selection.click();
                await expect(selection).toHaveAttribute('aria-pressed', 'true');
                if (state !== 'none') {
                    await page.getByRole('button', { name: 'Mostra combinazioni suggerite', exact: true }).click();
                    if (state === 'completed') await expect(section).toContainText('Nessuna combinazione raggiunge');
                    else await expect(page.getByRole('button', { name: 'Interrompi ricerca', exact: true })).toBeVisible();
                }
                const request = (await calls()).find(call => call.action === 'statistics-majority-suggestions');
                if (transition === 'clear') {
                    await page.getByRole('button', { name: 'Azzera sessione', exact: true }).click();
                    await expect(section).toHaveCount(0);
                }
                await page.getByRole('button', { name: 'Mostra nuova sessione', exact: true }).click();
                await expect(section).toBeVisible();
                await expect(selection).toHaveAttribute('aria-pressed', 'false');
                await expect.poll(async () => (await calls()).some(call =>
                    call.action === 'statistics' && call.resultId === 'new' && call.via === 'new-client')).toBe(true);
                const cancellations = (await calls()).filter(call => call.action === 'statistics-majority-cancel');
                expect(cancellations).toEqual(state === 'pending' && request ? [{ ...request, action: 'statistics-majority-cancel' }] : []);
                if (state === 'pending') {
                    await page.getByRole('button', { name: 'Completa ricerca precedente', exact: true }).click();
                    await expect(section).toBeVisible();
                    await expect(page.getByRole('button', { name: 'Mostra combinazioni suggerite', exact: true })).toBeVisible();
                    await expect(section).not.toContainText('Nessuna combinazione raggiunge');
                }
                expect(errors).toEqual([]);
            });
        }
    }
});

test('majority storage and RPC: 1000 synthetic runs, both laws, unknowns, ownership and cancellation', async ({ page }) => {
    const bundle = await build({ configFile: false, logLevel: 'error', build: { write: false, minify: false, lib: { entry: fileURLToPath(new URL('../fixtures/majority-storage.worker.ts', import.meta.url)), formats: ['es'] } } });
    let js = '';
    for (const output of Array.isArray(bundle) ? bundle : [bundle])
        if ('output' in output)
            for (const asset of output.output)
                if (asset.type === 'chunk' && asset.isEntry)
                    js = asset.code;
    await page.route('**/majority-storage.js', route => route.fulfill({ contentType: 'text/javascript', body: js }));
    // The storage worker needs only an origin, not the application startup or HMR client.
    await page.route('**/majority-storage-harness', route => route.fulfill({ contentType: 'text/html', body: '<html lang="it"><body>Storage fixture</body></html>' }));
    await page.goto('/majority-storage-harness');
    const value = await page.evaluate(() => new Promise<any>((resolve, reject) => {
        const worker = new Worker('/majority-storage.js', { type: 'module' });
        worker.onmessage = e => { worker.terminate(); resolve(e.data); };
        worker.onerror = e => { worker.terminate(); reject(new Error(e.message)); };
        worker.postMessage(null);
    }));
    expect(value.error).toBeUndefined();
    for (const item of value.observations) {
        expect(item.manual.ok, item.manual.error?.message).toBe(true);
        expect(item.manual.data.joint).toEqual({ wins: 999, losses: 0, unknown: 1 });
        expect(item.manual.data.chambers[0]).toMatchObject({ median: item.law === 'politiche-reform-2026-v1' ? 200 : 220, exact: 998 });
        const seats = item.law === 'politiche-reform-2026-v1' ? 200 : 220;
        expect(item.singleCatalogue.ok).toBe(true);
        expect(item.singleCatalogue.data).toMatchObject({ requested: 1000, simulation: 2, units: [expect.objectContaining({ observations: expect.objectContaining({ camera: { exact: null, confirmed: seats } }) })] });
        expect(item.single.ok).toBe(true);
        expect(item.single.data).toMatchObject({ simulation: 2, requested: 1, joint: { wins: 1, losses: 0, unknown: 0 } });
        expect(item.missing.ok).toBe(true);
        expect(item.missing.data).toMatchObject({ simulation: 3, requested: 1, joint: { wins: 0, losses: 0, unknown: 1 } });
        expect(item.singleSuggested.ok).toBe(true);
        expect(item.singleSuggested.data.levels).toEqual([1]);
        expect(item.singleSuggested.data.proposals.map((p: any) => p.result)).toEqual([item.single.data]);
        expect(item.invalidSimulation.ok).toBe(false);
        expect(item.suggested.data.proposals.map((p: any) => p.result)).toEqual([item.manual.data]);
        expect(item.suggested.data.proposals[0].levels).toEqual([0.5, 0.8, 0.95]);
        expect(item.updates.flatMap((u: any) => u.proposals)).toEqual(item.suggested.data.proposals);
        expect(item.foreign.ok).toBe(false);
        expect(item.invalid.ok).toBe(false);
        expect(item.cancelled.ok).toBe(true);
        expect(item.cancelled.data.status).toBe('interrupted');
    }
    const evidence = test.info().outputPath('majority-storage.json');
    await writeFile(evidence, JSON.stringify(value, null, 2), 'utf8');
    await test.info().attach('majority-storage.json', { path: evidence, contentType: 'application/json' });
});
