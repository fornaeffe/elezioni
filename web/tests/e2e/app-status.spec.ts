import { expect, test, type Page } from '@playwright/test';
import { politicsSessionsKey } from '../../src/lib/politics/workspace-controller';
import { installEditorPreparation } from '../fixtures/editor-preparation';

async function holdData(page: Page) {
  let release!: () => void;
  const pending = new Promise<void>(resolve => { release = resolve; });
  await page.route('**/data/**', async route => { await pending; await route.abort().catch(() => {}); });
  return release;
}

test('working status keeps its icon visible on mobile and respects reduced motion', async ({ page }) => {
  const release = await holdData(page);
  try {
    await page.setViewportSize({ width: 390, height: 700 });
    await page.goto(`${process.env.BASE_PATH ?? ''}/`);
    const box = page.locator('aside[aria-label="Stato dell\'applicazione"]');
    const toggle = page.getByRole('button', { name: /^Stato:/ });
    await expect(box).toHaveAttribute('data-state', 'ready');
    await expect(toggle.locator('svg')).toBeVisible();
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    await expect(page.getByLabel('Carica scenario', { exact: true })).toBeAttached();
    await expect(box).toHaveAttribute('data-state', 'working');
    await expect(toggle.locator('.working-icon svg')).toBeVisible();
    await expect(toggle.locator('.toggle-label')).toBeHidden();
    await expect(toggle.locator('.working-icon')).toHaveCSS('animation-duration', '1s');
    await page.emulateMedia({ reducedMotion: 'reduce' });
    await expect(toggle.locator('.working-icon svg')).toBeVisible();
    await expect(toggle.locator('.working-icon')).toHaveCSS('animation-name', 'none');
    await page.setViewportSize({ width: 1000, height: 700 });
    await expect(toggle.locator('.working-icon svg')).toBeVisible();
    await expect(toggle.locator('.toggle-label')).toBeVisible();
  } finally {
    release();
  }
});

test('status remains fixed and compact on mobile, with accessible error details', async ({ page }) => {
  // Exercise the working/error UI with controlled loading, without racing a
  // real model fit. Actual preparation is covered by the lifecycle suites.
  const release = await holdData(page);
  try {
  await page.setViewportSize({ width: 390, height: 700 });
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  const box = page.locator('aside[aria-label="Stato dell\'applicazione"]');
  const toggle = page.getByRole('button', { name: /^Stato:/ });
  await expect(toggle).toBeVisible();
  await expect(toggle.locator(':scope > span').last()).toBeHidden();
  const before = await box.boundingBox();
  await page.evaluate(() => window.scrollTo(0, document.body.scrollHeight));
  const after = await box.boundingBox();
  expect(Math.abs(before!.y - after!.y)).toBeLessThan(1);
  await page.getByLabel('Carica scenario', { exact: true }).setInputFiles({ name: 'bad.json', mimeType: 'application/json', buffer: Buffer.from('{') });
  await expect(box).toHaveAttribute('data-state', 'error');
  await expect(toggle.locator('svg')).toBeVisible();
  await toggle.click();
  await expect(box.locator('.entry').getByText('Scenario non caricato', { exact: true })).toBeVisible();
  await box.getByRole('button', { name: 'Chiudi avviso' }).click();
  await expect(box).toHaveAttribute('data-state', 'working');
  } finally { release(); }
});

test('the shared status box shows a new regional failure after dismissal', async ({ page }) => {
  await page.goto(`${process.env.BASE_PATH ?? ''}/emilia-romagna`);
  const box = page.locator('aside[aria-label="Stato dell\'applicazione"]');
  const input = page.locator('input[type=file]').first();
  const badFile = { name: 'bad.json', mimeType: 'application/json', buffer: Buffer.from('{') };
  await input.setInputFiles(badFile);
  await expect(box).toHaveAttribute('data-state', 'error');
  await page.getByRole('button', { name: /^Stato:/ }).click();
  const error = box.locator('.entry').filter({ hasText: 'Scenario regionale non caricato' });
  await expect(error).toBeVisible();
  await error.getByRole('button', { name: 'Chiudi avviso' }).click();
  await expect(box).toHaveAttribute('data-state', 'ready');
  await input.setInputFiles(badFile);
  await expect(error).toBeVisible();
});

test('editor loading can be cancelled and retried, and pending activity is removed on navigation', async ({ page }) => {
  await installEditorPreparation(page);
  const release = await holdData(page);
  try {
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    const box = page.getByRole('complementary', { name: "Stato dell'applicazione" });
    const toggle = box.getByRole('button', { name: /^Stato: Caricamento M\d/ });
    await toggle.click();
    const editor = box.locator('.entry').filter({ hasText: /^Caricamento M\d/ });
    await editor.getByRole('button', { name: 'Annulla', exact: true }).click();
    await expect(box).toHaveAttribute('data-state', 'ready');
    const cancelled = box.locator('.entry').filter({ hasText: 'Caricamento annullato' });
    await cancelled.getByRole('button', { name: 'Riprova' }).click();
    await expect(toggle).toBeVisible();

    // Keep a scenario transfer awaiting input as the client-side route changes.
    await page.evaluate(() => {
      const stream = File.prototype.stream;
      File.prototype.stream = function () {
        return this.name === 'pending.json' ? new ReadableStream<Uint8Array<ArrayBuffer>>() : stream.call(this);
      };
    });
    await page.getByLabel('Carica scenario', { exact: true }).setInputFiles({ name: 'pending.json', mimeType: 'application/json', buffer: Buffer.from('{}') });
    const transfer = box.getByText('Caricamento file', { exact: true });
    await expect(transfer).toBeVisible();
    await page.getByRole('link', { name: 'Home', exact: true }).click();
    await expect(box).toHaveAttribute('data-state', 'ready');
    await expect(box.getByRole('button', { name: 'Stato: Pronto' })).toHaveAttribute('aria-expanded', 'true');
    await expect(editor).toHaveCount(0);
    await expect(transfer).toHaveCount(0);
  } finally { release(); }
});

test('a temporary archive entry updates its progress and disappears when the transfer ends', async ({ page }) => {
  let release!: () => void;
  const pending = new Promise<void>(resolve => { release = resolve; });
  await page.route('**/__status-archive-reply', async route => {
    await pending;
    await route.fulfill({ body: '' });
  });
  await page.route('**/politics-workspace.worker-*.js', route => route.fulfill({
    contentType: 'text/javascript',
    body: `self.onmessage = async ({ data: { type, requestId, action } }) => {
      if (type !== 'result-service' || action !== 'import') return;
      self.postMessage({ type: 'result-service-progress', requestId, progress: { phase: 'reading', completed: 1, total: 2 } });
      await fetch('/__status-archive-reply');
      self.postMessage({ type, requestId, ok: false, error: { code: 'INVALID_ARCHIVE', message: 'Invalid archive' } });
    };`,
  }));
  try {
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    const box = page.getByRole('complementary', { name: "Stato dell'applicazione" });
    await box.getByRole('button', { name: /^Stato:/ }).click();
    await page.getByText('Caricamento, selezione e download dei risultati', { exact: true }).click();
    await page.getByLabel('Importa risultati', { exact: true }).setInputFiles({ name: 'results.json', mimeType: 'application/json', buffer: Buffer.from('{}') });
    const transfer = box.locator('.entry').filter({ hasText: 'Caricamento risultati' });
    await expect(transfer.getByText('Lettura e importazione · 50% della fase', { exact: true })).toBeVisible();
    release();
    await expect(box.getByText('INVALID_ARCHIVE', { exact: true })).toBeVisible();
    await expect(transfer).toHaveCount(0);
  } finally { release(); }
});

test('a failed editor load stays retryable after an unrelated scenario edit', async ({ page }) => {
  await installEditorPreparation(page);
  let fail = true;
  await page.route('**/data/**', route => fail ? route.abort() : route.continue());
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  const box = page.getByRole('complementary', { name: "Stato dell'applicazione" });
  await box.getByRole('button', { name: 'Stato: Dati dell’editor non caricati' }).click();
  const loadError = box.locator('.entry').filter({ hasText: 'EDITOR_LOAD_FAILED' });
  const name = page.getByLabel('Nome scenario', { exact: true });
  await name.fill('Scenario dopo un errore di caricamento');
  await name.blur();
  await expect(loadError).toBeVisible();
  fail = false;
  await loadError.getByRole('button', { name: 'Riprova' }).click();
  await expect(box.locator('.entry').getByText(/dati verificati/)).toBeVisible();
  await expect(loadError).toHaveCount(0);
});

test('the status box presents a structured worker error with actionable guidance', async ({ page }) => {
  const diagnostic = { code: 'REFERENCE_SUBJECT', name: 'Error', message: 'component references require a declared new component', stack: 'private stack' };
  await page.route('**/politics-workspace.worker-*.js', route => route.fulfill({
    contentType: 'text/javascript',
    body: `self.onmessage = ({ data: { type, requestId, action } }) => {
      if (action === 'prepare') self.postMessage({ type, requestId, ok: false, error: ${JSON.stringify(diagnostic)} });
    };`,
  }));

  const release = await holdData(page);
  try {
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    const box = page.locator('aside[aria-label="Stato dell\'applicazione"]');
    await expect(box.getByRole('status')).toHaveText(/Impossibile preparare il modello.*Controlla che i riferimenti/);
    await box.getByRole('button', { name: 'Stato: Impossibile preparare il modello' }).click();
    const entry = box.locator('.entry').filter({ hasText: diagnostic.code });
    await expect(entry.getByText(/Controlla che i riferimenti/)).toBeVisible();
    await expect(entry.getByText(diagnostic.code, { exact: true })).toBeVisible();
    await expect(entry).toContainText(diagnostic.message);
    await expect(entry).not.toContainText(/Error:|private stack/);
  } finally { release(); }
});

test('dismissing a politics error survives a subsequent execution status change', async ({ page }) => {
  await page.addInitScript(key => localStorage.setItem(key, '{'), politicsSessionsKey);
  await page.route('**/politics-workspace.worker-*.js', route => route.fulfill({
    contentType: 'text/javascript',
    body: `self.onmessage = ({ data: { type, requestId, action } }) => {
      if (action === 'cancel') self.postMessage({ type, requestId, ok: true, data: null });
    };`,
  }));
  const release = await holdData(page);
  try {
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    const box = page.getByRole('complementary', { name: "Stato dell'applicazione" });
    await box.getByRole('button', { name: 'Stato: Indice delle sessioni non caricato' }).click();
    await box.getByRole('button', { name: 'Chiudi avviso' }).click();
    await expect(box).toHaveAttribute('data-state', 'working');
    const preparation = box.locator('.entry').filter({ hasText: 'Preparazione del modello' });
    await preparation.getByRole('button', { name: 'Annulla', exact: true }).click();
    await expect(box.getByText('Preparazione annullata', { exact: true })).toBeVisible();
    await expect(box.getByText('Indice delle sessioni non caricato', { exact: true })).toHaveCount(0);
  } finally { release(); }
});

test('an unavailable local result keeps its diagnostic code and its operation label', async ({ page }) => {
  await installEditorPreparation(page);
  await page.addInitScript(key => {
    localStorage.setItem(key, JSON.stringify({
      owner: 'test-owner', selected: 'missing', sessions: [{
        id: 'missing', law: 'politiche-reform-2026-v1', model: 'M02@3.0.0', createdAt: '2026-11-27T00:00:00Z',
        renewal: 'joint', completed: 0, requested: 1,
      }],
    }));
  }, politicsSessionsKey);
  const release = await holdData(page);
  try {
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
    const box = page.locator('aside[aria-label="Stato dell\'applicazione"]');
    await box.getByRole('button', { name: 'Stato: Sessione selezionata non disponibile' }).click();
    const entry = box.locator('.entry').filter({ hasText: 'RESULT_SERVICE_ERROR' });
    await expect(entry.getByText('RESULT_SERVICE_ERROR', { exact: true })).toBeVisible();
    await expect(entry).toContainText('Local result session is unavailable');
  } finally { release(); }
});

