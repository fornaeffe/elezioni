import { expect, test } from '@playwright/test';
import { existsSync } from 'node:fs';
import { resolve } from 'node:path';
import { createDefaultRegionalErScenario, regionalErScenarioStorageKey, serializeRegionalErScenario } from '../../src/lib/scenario/regional-er';

const hasRegionalErStaticSnapshot = existsSync(resolve(process.cwd(), 'static/data/v1/regional-er-static.json'));

test('persists regional scenario edits, imports and reset across reloads', async ({ page }) => {
  await page.goto(`${process.env.BASE_PATH ?? ''}/emilia-romagna`);
  const name = page.getByLabel('Nome scenario', { exact: true });
  const abstention = page.getByLabel('Astensione elettori');
  await name.fill('Regional draft');
  await abstention.fill('33.5');
  await page.reload();
  await expect(name).toHaveValue('Regional draft');
  await expect(abstention).toHaveValue('33.5');
  await expect(page.getByLabel('Usa astensione')).toBeChecked();

  const defaults = createDefaultRegionalErScenario();
  const imported = serializeRegionalErScenario({ ...defaults, name: 'Imported regional draft' });
  await page.getByTestId('regional-scenario-file-input').setInputFiles({
    name: 'regional-scenario.json', mimeType: 'application/json', buffer: Buffer.from(imported)
  });
  await expect(name).toHaveValue('Imported regional draft');
  await page.reload();
  await expect(name).toHaveValue('Imported regional draft');

  page.once('dialog', dialog => dialog.accept());
  await page.getByRole('button', { name: 'Reset', exact: true }).click();
  await expect(name).toHaveValue(defaults.name);
  await page.reload();
  await expect(name).toHaveValue(defaults.name);
});

test('keeps regional edits when saving fails and retries on the next edit', async ({ page }) => {
  await page.addInitScript(key => {
    const setItem = Storage.prototype.setItem;
    Storage.prototype.setItem = function (itemKey, value) {
      if (itemKey === key && JSON.parse(value).scenario.name === 'Draft with failed save') {
        throw new DOMException('Regional draft storage is full', 'QuotaExceededError');
      }
      return setItem.call(this, itemKey, value);
    };
  }, regionalErScenarioStorageKey);
  await page.goto(`${process.env.BASE_PATH ?? ''}/emilia-romagna`);

  const name = page.getByLabel('Nome scenario', { exact: true });
  await name.fill('Draft with failed save');
  await expect(page.getByRole('heading', { level: 1 })).toHaveText('Draft with failed save');
  await expect(page.getByLabel('Avvisi simulazione')).toContainText('Regional draft storage is full');

  await name.fill('Draft saved on next edit');
  await page.reload();
  await expect(name).toHaveValue('Draft saved on next edit');
});

test('runs the Emilia-Romagna regional worker path from the scenario editor', async ({ page }) => {
  test.skip(
    !hasRegionalErStaticSnapshot,
    'Generated regional Emilia-Romagna static snapshot is missing. Run npm run data:prepare -- --download first.'
  );
  await page.goto(`${process.env.BASE_PATH ?? ''}/emilia-romagna`);

  await expect(page.getByRole('heading', { name: /Emilia-Romagna/ })).toBeVisible();
  await expect(page.getByText('senza generazione di candidati individuali')).toBeVisible();
  await expect(page.getByLabel('Tipo candidato')).toHaveCount(0);
  await expect(page.locator('.candidate-template-group')).toHaveCount(0);

  const name = page.getByLabel('Nome scenario', { exact: true });
  await name.fill('Executed regional scenario');
  await page.getByLabel('Simulazioni').fill('1');
  await page.getByRole('button', { name: 'Esegui' }).click();

  await expect(page.getByLabel('Note simulazione')).toContainText('REGIONAL_ER_STATIC_SNAPSHOT', { timeout: 30_000 });
  await expect(page.getByLabel('Avvisi simulazione')).toContainText('WORKSPACE_DATA_ASSUMPTION');
  await expect(page.getByLabel('Avvisi simulazione')).toContainText('dati assenti, non zeri');
  await expect(page.getByRole('table', { name: 'Regional election overview' })).toBeVisible();
  await expect(page.getByRole('table', { name: 'Regional coalition outcomes' })).toBeVisible();
  await expect(page.getByRole('table', { name: 'Regional province seats by list' })).toBeVisible();
  await expect(page.getByRole('region', { name: 'Seggi medi per lista' })).toBeVisible();
  await expect(page.getByRole('region', { name: 'Percentuali medie sui voti validi' })).toBeVisible();
  await expect(page.getByRole('button', { name: 'Scarica risultati compressi' })).toBeVisible();
  await expect(page.getByRole('button', { name: 'Scarica risultati CSV' })).toBeVisible();
  await expect(page.getByRole('table', { name: 'Generated regional runs' })).toHaveCount(0);
  await page.getByRole('button', { name: 'Mostra dettagli' }).click();
  await expect(page.getByRole('table', { name: 'Generated regional runs' })).toBeVisible();

  await name.fill('Edited after execution');
  await page.getByRole('button', { name: 'Ripristina scenario dei risultati' }).click();
  await expect(page.getByTestId('regional-stale-result-warning')).toHaveCount(0);
  await expect(page.getByRole('table', { name: 'Regional election overview' })).toBeVisible();
  await page.reload();
  await expect(name).toHaveValue('Executed regional scenario');
});
