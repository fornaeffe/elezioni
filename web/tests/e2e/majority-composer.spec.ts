import { test, expect } from '@playwright/test';
import { build } from 'vite';
import { svelte } from '@sveltejs/vite-plugin-svelte';
import { fileURLToPath } from 'node:url';
import { writeFile } from 'node:fs/promises';
test('majority composer: lazy RPC, coalition selection, current results, suggestions, mobile and keyboard', async ({ page }) => {
    const bundle = await build({ configFile: false, plugins: [svelte({ compilerOptions: { experimental: { async: true } } })], resolve: { conditions: ['browser'] }, logLevel: 'error', build: { write: false, minify: false, lib: { entry: fileURLToPath(new URL('../fixtures/majority-composer-harness.ts', import.meta.url)), formats: ['es'] } } });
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
    await page.route('**/majority-harness', route => route.fulfill({ contentType: 'text/html', body: `<html lang="it"><head><style>body{margin:8px;font-family:sans-serif}*{box-sizing:border-box}${css}</style></head><body><script type="module" src="/majority-harness.js"></script></body></html>` }));
    await page.goto('/majority-harness');
    const section = page.getByRole('region', { name: 'Compositore di maggioranze', exact: true });
    await expect(section).toBeAttached();
    expect(await page.evaluate(() => (window as any).majorityCalls)).toEqual([]);
    await section.locator('summary').focus();
    await page.keyboard.press('Enter');
    await expect(page.getByRole('checkbox', { name: 'Lista A', exact: true })).toBeVisible();
    await page.getByRole('checkbox', { name: 'Lista A', exact: true }).check();
    await page.getByRole('checkbox', { name: 'Lista autonoma X', exact: true }).check();
    await page.getByRole('checkbox', { name: 'Lista A', exact: true }).uncheck();
    await expect(section).toContainText('Mediana dei seggi: 200 (1000/1000)');
    await expect(section).toContainText('Maggioranza contemporanea Camera–Senato: 100%');
    await page.getByRole('button', { name: 'Svuota selezione' }).click();
    await page.getByRole('button', { name: 'Coalizione C: seleziona/deseleziona coalizione', exact: true }).click();
    await expect(page.getByRole('checkbox', { name: 'Uninominali di C' })).toBeChecked();
    await expect(section).toContainText('Mediana dei seggi: 200 (1000/1000)');
    await section.locator('summary').click();
    await section.locator('summary').click();
    await expect(page.getByRole('checkbox', { name: 'Lista A', exact: true })).toBeChecked();
    expect((await page.evaluate(() => (window as any).majorityCalls)).filter((c: any) => c.action === 'statistics-majority-suggestions')).toHaveLength(0);
    await page.getByRole('button', { name: 'Mostra combinazioni suggerite', exact: true }).click();
    const rows = section.getByRole('listitem');
    await expect(rows.first()).toContainText('Lista autonoma X');
    await rows.first().getByRole('button', { name: 'Usa questa combinazione' }).click();
    await expect(page.getByRole('checkbox', { name: 'Lista autonoma X', exact: true })).toBeChecked();
    await expect(page.getByRole('checkbox', { name: 'Lista A', exact: true })).not.toBeChecked();
    await page.setViewportSize({ width: 360, height: 800 });
    expect(await section.evaluate(el => el.scrollWidth <= el.clientWidth)).toBe(true);
    await page.screenshot({ path: test.info().outputPath('majority-mobile.png'), fullPage: true });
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
        expect(item.suggested.data.results).toEqual([item.manual.data]);
        expect(item.foreign.ok).toBe(false);
        expect(item.invalid.ok).toBe(false);
        expect(item.cancelled.ok).toBe(false);
    }
    const evidence = test.info().outputPath('majority-storage.json');
    await writeFile(evidence, JSON.stringify(value, null, 2), 'utf8');
    await test.info().attach('majority-storage.json', { path: evidence, contentType: 'application/json' });
});
