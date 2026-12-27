import { readFile } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { type Page } from '@playwright/test';
import { expect, test } from '../fixtures/editor-preparation';
import authored from '../../../data/politics-default-scenario.json' with { type: 'json' };
import { decodeScenario, encodeScenario } from '../../src/lib/politics/scenario/serialization';
import { createDefaultCommonPoliticsScenario } from '../../src/lib/politics/scenario/defaults';
import { politicsDraftKey } from '../../src/lib/politics/files/draft';
import { createCandidate, selectLaw, setCoalitionScope, setFilings, setMembers, setMembershipLock, setRenewal, upsertPlacement } from '../../src/lib/politics/scenario/edits';
import type { Location } from '../../src/lib/politics/scenario/schema';
import { waitForPoliticsReady } from '../fixtures/politics-readiness';

const base = process.env.BASE_PATH ?? '';
test.setTimeout(90_000);

test('fixed bonus incompatibility explains the explicit ordinary witness without adding candidatures', async ({ page }) => {
  await page.addInitScript(({ key, scenario }) => localStorage.setItem(key, JSON.stringify(scenario)),
    { key: politicsDraftKey, scenario: createDefaultCommonPoliticsScenario() });
  await page.addInitScript(() => {
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function(message: any, options?: any) {
      if (message.type === 'politics-task' && message.action === 'prepare') {
        queueMicrotask(() => this.dispatchEvent(new MessageEvent('message', { data: {
          type: 'politics-task', requestId: message.requestId, ok: false,
          error: { code: 'POLITICS_BONUS_CANDIDATURES_INCOMPATIBLE',
            message: 'Supplied candidates/prefix capacity cannot fill bonus slate camera/territory/list; fixed bonus candidates: Manual candidate (manual)' }
        } })));
        return;
      }
      post.call(this, message, options);
    };
  });
  await page.goto(`${base}/politics/editor`);
  const status = page.locator('aside[aria-label="Stato dell\'applicazione"]');
  await expect(status).toHaveAttribute('data-state', 'error');
  const toggle = status.getByRole('button', { name: /^Stato:/ });
  if (await toggle.getAttribute('aria-expanded') !== 'true') await toggle.click();
  await expect(status).toContainText('Impossibile completare i listini del premio');
  await expect(status).toContainText('candidatura ordinaria valida nella circoscrizione');
  await expect(status).toContainText('vincoli di genere');
  await expect(status).toContainText('POLITICS_BONUS_CANDIDATURES_INCOMPATIBLE');
  await expect(status).toContainText('Manual candidate (manual)');
  const saved = await draft(page);
  expect(saved.candidates).toEqual(authored.candidates);
  expect(saved.lawSettings["politiche-reform-2026-v1"].placements).toEqual(authored.lawSettings["politiche-reform-2026-v1"].placements);
});
const available = [authored.data.historical, authored.data.catalogue, authored.data.electorate,
  ...Object.values(authored.data.lawAssets).flatMap(a => [a.geography, a.seats, ...a.models.M01, ...a.models.M02])].every(p => existsSync(`static/${p.uri}`));
test.skip(!available, 'Common editor requires generated production politics bundles.');

async function ready(page: Page) {
  await expect(page.locator('aside[aria-label="Stato dell\'applicazione"]')).toContainText('dati verificati', { timeout: 120_000 });
  await waitForPoliticsReady(page, true);
}
async function open(page: Page, title: string | RegExp) {
  const summary = page.locator('summary').filter({ hasText: title }).first();
  if (!await summary.evaluate(el => (el.parentElement as HTMLDetailsElement).open)) await summary.click();
}
async function draft(page: Page) { return page.evaluate(key => JSON.parse(localStorage.getItem(key)!), politicsDraftKey); }
function filingConfirmation(page: Page) {
  return page.getByRole('dialog', { name: /^Conferma (?:deposito|rimozione dei depositi)$/ });
}

test('common law/model selections, deferred settings, seeds and locks survive reload and both files', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/);
  await page.getByLabel('Generatore dei voti', { exact: true }).selectOption('M01'); await ready(page);
  await page.getByRole('combobox', { name: 'Legge elettorale', exact: true }).selectOption('politiche-r-parity-v1'); await ready(page);
  await expect(page.getByLabel('Generatore dei voti', { exact: true })).toHaveValue('M01');
  await expect(page.getByLabel('Generatore dei voti').locator('option[value=M02]')).toHaveJSProperty('disabled', false);
  await expect(page.getByLabel('Generatore dei voti').locator('option[value=M02]')).toContainText('3.0.0');
  await page.getByLabel('Generatore dei voti', { exact: true }).selectOption('M02'); await ready(page);
  expect((await draft(page)).selection.generatorsByLaw['politiche-r-parity-v1']).toEqual({ id: 'M02', version: '3.0.0' });
  await page.getByRole('combobox', { name: 'Legge elettorale', exact: true }).selectOption('politiche-reform-2026-v1'); await ready(page);
  await expect(page.getByLabel('Generatore dei voti', { exact: true })).toHaveValue('M01');
  await open(page, /^Impostazioni avanzate della simulazione$/);
  await page.getByLabel('Seed del fitting', { exact: true }).fill('fit-preserved'); await page.getByLabel('Seed del fitting', { exact: true }).blur();
  const before = await draft(page);
  await page.getByRole('button', { name: 'Genera seed casuale delle simulazioni' }).click();
  let stored = await draft(page);
  expect(stored.execution.fittingSeed).toBe('fit-preserved');
  expect(stored.execution.simulationSeed).not.toBe(before.execution.simulationSeed);
  expect(stored.modelSettings).toEqual(authored.modelSettings);
  const gzipDownload = page.getByRole('button', { name: 'Scarica scenario JSON.gz', exact: true });
  const downloadOptions = page.getByRole('button', { name: 'Opzioni di download dello scenario', exact: true });
  const jsonDownload = page.getByRole('menuitem', { name: 'Scarica scenario JSON', exact: true });
  await expect(jsonDownload).toBeHidden();
  await gzipDownload.focus();
  await page.keyboard.press('Tab');
  await expect(downloadOptions).toBeFocused();
  await expect(downloadOptions).toHaveCSS('outline-style', 'solid');
  await page.keyboard.press('ArrowDown');
  await expect(downloadOptions).toHaveAttribute('aria-expanded', 'true');
  await expect(jsonDownload).toBeFocused();
  await page.keyboard.press('Escape');
  await expect(downloadOptions).toBeFocused();
  await expect(downloadOptions).toHaveCSS('outline-style', 'solid');
  await expect(jsonDownload).toBeHidden();
  await downloadOptions.click();
  await expect(jsonDownload).toBeVisible();
  await page.getByRole('heading', { name: 'Simulatore delle elezioni politiche', exact: true }).click();
  await expect(jsonDownload).toBeHidden();

  for (const gzip of [true, false]) {
    if (!gzip) await downloadOptions.click();
    const download = page.waitForEvent('download');
    if (gzip) await gzipDownload.click();
    else await jsonDownload.click();
    const file = await download, path = await file.path();
    expect(file.suggestedFilename()).toBe(gzip ? 'scenario-politiche.json.gz' : 'scenario-politiche.json');
    await expect(jsonDownload).toBeHidden();
    const bytes = new Uint8Array(await readFile(path!));
    expect(decodeScenario(bytes)).toEqual(stored);
    await page.getByLabel('Carica scenario', { exact: true }).setInputFiles({ name: file.suggestedFilename(), mimeType: 'application/octet-stream', buffer: Buffer.from(bytes) });
    await ready(page);
  }
  await page.reload(); await ready(page); await open(page, /^Impostazioni avanzate dello scenario$/);
  await expect(page.getByLabel('Generatore dei voti')).toHaveValue('M01');
  expect(await draft(page)).toEqual(stored);
});

test('non-valid reference grids reflow and preserve uncertainty and local tree declarations', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/);
  const section = page.locator('details').filter({ has: page.locator(':scope > summary').filter({ hasText: /^Impostazioni avanzate dello scenario$/ }) });
  const referenceLabel = 'Astensione e voti non validi Camera';
  await section.locator('summary').filter({ hasText: /^Astensione e voti non validi/ }).click();
  const nationalGrid = section.getByRole('group', { name: 'Riferimenti nazionali', exact: true });
  await expect(nationalGrid.getByLabel('Astensione e voti non validi (%)', { exact: true })).toBeVisible();
  const input = section.getByLabel(`${referenceLabel} (%)`, { exact: true });
  await expect(input).toBeVisible(); await expect(input).toHaveValue('');
  await input.fill('0'); await input.blur();
  await expect(section.getByLabel(`SD ${referenceLabel} (punti percentuali)`, { exact: true })).toBeDisabled();
  let stored = await draft(page);
  expect(stored.nonValidReferences.find((r: { channel: string; scope: { kind: string } }) => r.channel === 'camera' && r.scope.kind === 'national')).toMatchObject({ mean: 0, uncertainty: { sdPercentagePoints: 0, origin: 'default' } });
  await input.fill('10'); await input.blur();
  const nationalSd = section.getByLabel(`SD ${referenceLabel} (punti percentuali)`, { exact: true });
  await expect(nationalSd).toHaveValue('1');
  await nationalSd.fill('2'); await nationalSd.blur();
  await expect(nationalSd).toHaveAccessibleDescription('Esplicita');
  await section.getByRole('button', { name: `Usa SD predefinita per ${referenceLabel}`, exact: true }).click();
  await expect(nationalSd).toHaveValue('1');
  await expect(nationalSd).toHaveAccessibleDescription('Predefinita');
  await open(page, /^Lombardia$/);
  await expect(section.locator('summary').filter({ hasText: /^Provincia: Varese$/ })).toBeVisible();
  await expect(section.locator('summary').filter({ hasText: /^Provincia: Como$/ })).toBeVisible();
  const emilia = section.locator('summary').filter({ hasText: /^Emilia-Romagna(?: ·|$)/ });
  await expect(emilia).toHaveText('Emilia-Romagna');
  await emilia.click();
  const provinceLabel = 'Provincia: Bologna';
  const provinceHeading = /^Provincia: Bologna(?: ·|$)/;
  const province = section.locator('summary').filter({ hasText: provinceHeading });
  await expect(province).toHaveText(provinceLabel);
  await province.click();
  const provinceGrid = section.getByRole('group', { name: `Riferimenti per ${provinceLabel}`, exact: true });
  const local = provinceGrid.getByLabel(`${provinceLabel} comune (%)`, { exact: true });
  const localCamera = provinceGrid.getByLabel(`${provinceLabel} Camera (%)`, { exact: true });
  const localSd = provinceGrid.getByLabel(`SD ${provinceLabel} comune (punti percentuali)`, { exact: true });
  await expect(local).toHaveAttribute('placeholder', '% auto');
  await local.fill('5'); await local.blur();
  await expect(province).toHaveText(`${provinceLabel} · 1 dichiarazioni`);
  await expect(emilia).toHaveText('Emilia-Romagna · 1 dichiarazioni');
  await expect(emilia.locator('.summary-count')).toHaveCSS('font-weight', '400');
  const desktopQuota = (await local.boundingBox())!;
  const desktopCamera = (await localCamera.boundingBox())!;
  expect(desktopCamera.y).toBeCloseTo(desktopQuota.y, 0);
  expect(desktopCamera.x).toBeGreaterThan(desktopQuota.x);
  expect((await localSd.boundingBox())!.y).toBeGreaterThan(desktopQuota.y);

  await page.setViewportSize({ width: 320, height: 900 });
  const mobileQuota = (await local.boundingBox())!;
  const mobileCamera = (await localCamera.boundingBox())!;
  const mobileSd = (await localSd.boundingBox())!;
  expect(mobileCamera.x).toBeCloseTo(mobileQuota.x, 0);
  expect(mobileCamera.y).toBeGreaterThan(mobileQuota.y);
  expect(mobileSd.y).toBeCloseTo(mobileQuota.y, 0);
  expect(mobileSd.x + mobileSd.width).toBeLessThanOrEqual(320);
  await provinceGrid.getByRole('button', { name: 'Aiuto per Quota (%)', exact: true }).click();
  await expect(page.locator('[popover]:popover-open')).toContainText(/elettori.*nel territorio.*% auto.*zero è un valore esplicito/);
  await page.keyboard.press('Escape');

  const generator = section.getByLabel('Generatore dei voti', { exact: true });
  async function selectGeneratorAndOpenProvince(model: 'M01' | 'M02') {
    await generator.selectOption(model); await ready(page);
    await open(page, /^Astensione e voti non validi/);
    await open(page, /^Emilia-Romagna(?: ·|$)/);
    await open(page, provinceHeading);
  }
  await selectGeneratorAndOpenProvince('M01');
  await expect(local).toHaveValue('5');
  await expect(localSd).toHaveCount(0);
  await expect(provinceGrid.getByRole('button', { name: 'Aiuto per SD (p.p.)', exact: true })).toHaveCount(0);
  await selectGeneratorAndOpenProvince('M02');
  await expect(localSd).toHaveValue('2.5');
  await page.getByLabel('Camere da rinnovare').selectOption('camera');
  stored = await draft(page);
  expect(stored.nonValidReferences.some((r: { scope: { kind: string; code: string }; mean: number }) => r.scope.kind === 'province' && r.scope.code === '037' && r.mean === 0.05)).toBe(true);
  await section.getByRole('button', { name: `Rimuovi ${referenceLabel}`, exact: true }).click();
  await expect(input).toHaveValue('');
  expect((await draft(page)).nonValidReferences).toHaveLength(authored.nonValidReferences.length + 1);
  await section.getByRole('button', { name: `Rimuovi ${provinceLabel} comune`, exact: true }).click();
  await expect(province).toHaveText(provinceLabel);
  await expect(emilia).toHaveText('Emilia-Romagna');

  const provinceDetails = province.locator('..');
  await provinceDetails.getByRole('searchbox', { name: 'Cerca territorio' }).fill('Bologna');
  await provinceDetails.locator('summary').filter({ hasText: /^Bologna$/ }).click();
  const leaf = provinceDetails.getByRole('group', { name: 'Riferimenti per Bologna', exact: true });
  const leafQuota = leaf.getByLabel('Bologna comune (%)', { exact: true });
  await leafQuota.fill('4'); await leafQuota.blur();
  const leafSd = leaf.getByLabel('SD Bologna comune (punti percentuali)', { exact: true });
  await expect(leafSd).toHaveValue('2');
  const leafBounds = (await leafSd.boundingBox())!;
  expect(leafBounds.x + leafBounds.width).toBeLessThanOrEqual(320);
  await expect(province).toHaveText(`${provinceLabel} · 1 dichiarazioni`);

  const removeSubtree = provinceDetails.getByRole('button', { name: 'Rimuovi riferimenti nel territorio e discendenti', exact: true });
  await expect(removeSubtree).toHaveCSS('border-top-style', 'solid');
  await expect(removeSubtree.locator('svg')).toHaveAttribute('aria-hidden', 'true');
  const buttonBounds = (await removeSubtree.boundingBox())!;
  expect(buttonBounds.x + buttonBounds.width).toBeLessThanOrEqual(320);
  const labelLineCount = await removeSubtree.locator('span').evaluate(label => {
    const range = document.createRange();
    range.selectNodeContents(label);
    return range.getClientRects().length;
  });
  expect(labelLineCount).toBeGreaterThan(1);
  await removeSubtree.click();
  await expect(leafQuota).toHaveValue('');
  await expect(emilia).toHaveText('Emilia-Romagna');
});

test('new lists initialize every law, tri-state filings and linked/unlinked chamber memberships', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await page.getByLabel('Nuova lista', { exact: true }).fill('Lista nuova');
  await page.getByRole('button', { name: 'Aggiungi lista', exact: true }).click();
  let stored = await draft(page), list = stored.subjects.lists.find((l: { name: string }) => l.name === 'Lista nuova');
  expect(stored.memberships.find((m: { listId: string }) => m.listId === list.id)).toMatchObject({ camera: [], senato: [], locked: true });
  for (const block of Object.values(stored.lawSettings) as { filings: { listId: string; locations: unknown[] }[] }[]) expect(block.filings.find(f => f.listId === list.id)!.locations.length).toBeGreaterThan(0);
  const article = page.getByRole('article', { name: 'Lista nuova', exact: true });
  await article.getByRole('button', { name: /^Opzioni lista/ }).click();
  const filingSummary = article.locator('summary').filter({ hasText: /^Depositi e candidati$/ });
  const filingSection = filingSummary.locator('..');
  const wholeTree = article.getByRole('checkbox', { name: 'Deposita in tutti i collegi modificabili', exact: true });
  const checkboxLabel = wholeTree.locator('..');
  const all = article.getByRole('checkbox', { name: 'Deposita tutta Camera', exact: true });
  await expect(wholeTree).toBeVisible();
  await expect(wholeTree).toBeChecked();
  await expect(checkboxLabel).toHaveAttribute('title', 'Deposita in tutti i collegi modificabili');
  await expect(checkboxLabel).toHaveCSS('background-color', 'rgb(228, 245, 233)');
  await expect(filingSection).toHaveJSProperty('open', false);
  const marker = (await filingSummary.locator('[aria-hidden="true"]').boundingBox())!;
  const checkbox = (await checkboxLabel.boundingBox())!;
  const title = (await filingSummary.getByText('Depositi e candidati', { exact: true }).boundingBox())!;
  expect(marker.x + marker.width).toBeLessThanOrEqual(checkbox.x);
  expect(checkbox.x + checkbox.width).toBeLessThanOrEqual(title.x);
  await expect(all).toHaveCount(0);
  const confirmation = filingConfirmation(page);
  const cancel = confirmation.getByRole('button', { name: 'Annulla', exact: true });
  const deposit = confirmation.getByRole('button', { name: 'Deposita', exact: true });
  const remove = confirmation.getByRole('button', { name: 'Rimuovi depositi', exact: true });
  await wholeTree.press('Space');
  await expect(confirmation).toHaveAccessibleDescription(/rimuovendo il deposito di Lista nuova in tutti i collegi modificabili\. La modifica cambierà \d+ collegi/);
  await expect(cancel).toBeFocused();
  expect(await draft(page)).toEqual(stored);
  await cancel.click();
  await expect(confirmation).toBeHidden();
  await expect(wholeTree).toBeFocused();
  await expect(wholeTree).toBeChecked();
  expect(await draft(page)).toEqual(stored);
  await wholeTree.press('Space');
  await remove.click();
  await expect(wholeTree).not.toBeChecked();
  await expect(checkboxLabel).toHaveCSS('background-color', 'rgb(255, 240, 237)');
  await expect(filingSection).toHaveJSProperty('open', false);
  await page.keyboard.press('Tab');
  await expect(filingSummary).toBeFocused();
  await filingSummary.press('Space');
  await expect(filingSection).toHaveJSProperty('open', true);
  const cameraSummary = article.locator('summary').filter({ hasText: /^Camera$/ });
  await expect(all).toBeVisible();
  await all.click();
  await expect(confirmation).toHaveAccessibleDescription(/depositando Lista nuova in Camera\. La modifica cambierà \d+ collegi/);
  await deposit.click();
  await expect(cameraSummary.locator('..')).toHaveJSProperty('open', false);
  await expect(wholeTree).toHaveJSProperty('indeterminate', true);
  await expect(checkboxLabel).toHaveCSS('background-color', 'rgb(255, 247, 223)');
  const partial = await draft(page);
  await wholeTree.click();
  await expect(confirmation).toBeVisible();
  await page.keyboard.press('Escape');
  await expect(confirmation).toBeHidden();
  await expect(wholeTree).toBeFocused();
  await expect(wholeTree).toHaveJSProperty('indeterminate', true);
  expect(await draft(page)).toEqual(partial);
  await wholeTree.click();
  await deposit.click();
  await expect(wholeTree).toBeChecked();
  await expect(wholeTree).toHaveJSProperty('indeterminate', false);
  await expect(filingSection).toHaveJSProperty('open', true);
  await expect(all).toBeChecked();
  await all.click();
  await remove.click();
  stored = await draft(page);
  expect(stored.lawSettings['politiche-reform-2026-v1'].filings.find((f: { listId: string }) => f.listId === list.id).locations.every((l: { chamber: string }) => l.chamber === 'senato')).toBe(true);
  await open(page, /^Impostazioni avanzate dello scenario$/); await open(page, /^Componenti delle liste future$/);
  await open(page, /^Lista nuova · Camera/);
  const membership = page.locator('details').filter({ has: page.locator(':scope > summary').filter({ hasText: /^Lista nuova · Camera/ }) }).last();
  await expect(membership.getByLabel('Aggiungi componente senato')).toBeDisabled();
  await membership.getByLabel('Collega Camera e Senato').uncheck();
  await expect(membership.getByLabel('Aggiungi componente senato')).toBeEnabled();
  await membership.getByLabel('Collega Camera e Senato').check();
  await expect(membership.getByLabel('Aggiungi componente senato')).toBeDisabled();
});

test('whole-tree filings preserve excluded declarations and candidate pins', async ({ page }) => {
  const law = 'politiche-reform-2026-v1';
  const listId = 'fdi';
  let scenario = createDefaultCommonPoliticsScenario();
  const locations = scenario.lawSettings[law].filings.find(filing => filing.listId === listId)!.locations;
  const camera = locations.find(location => location.chamber === 'camera')!;
  const senate = locations.filter(location => location.chamber === 'senato');
  expect(senate.length).toBeGreaterThan(0);
  scenario = setCoalitionScope(scenario, 'centrodestra', ['camera']);
  scenario = setRenewal(scenario, 'senato');
  scenario = setFilings(scenario, law, listId, [camera, ...senate]);
  scenario = createCandidate(scenario, { id: 'pin', name: 'Candidata fissata', gender: 'female', birthDate: '1970-01-01', availability: { kind: 'available' } });
  scenario = upsertPlacement(scenario, law, {
    id: 'retained-pin', candidateId: 'pin', location: camera, owner: { kind: 'list', id: listId },
    role: 'ordinary', position: 1, affiliationListId: listId
  });
  await page.addInitScript(({ key, scenario }) => localStorage.setItem(key, JSON.stringify(scenario)), { key: politicsDraftKey, scenario });
  await page.goto(`${base}/politics/editor`); await ready(page);
  const article = page.getByRole('article', { name: "Fratelli d'Italia", exact: true });
  await article.getByRole('button', { name: /^Opzioni lista/ }).click();
  const summary = article.locator('summary').filter({ hasText: /^Depositi e candidati/ });
  const wholeTree = article.getByRole('checkbox', { name: 'Deposita in tutti i collegi modificabili', exact: true });
  await expect(wholeTree).toHaveJSProperty('indeterminate', true);
  await wholeTree.press('Space');
  await filingConfirmation(page).getByRole('button', { name: 'Deposita', exact: true }).click();
  await expect(wholeTree).toBeChecked();
  await expect(summary.locator('..')).toHaveJSProperty('open', false);
  const savedLocations = async (): Promise<Location[]> => (await draft(page)).lawSettings[law].filings
    .find((filing: { listId: string }) => filing.listId === listId).locations;
  const filed = await savedLocations();
  expect(filed.filter(location => location.chamber === 'camera').length).toBeGreaterThan(1);
  expect(filed.filter(location => location.chamber === 'senato')).toEqual(senate);

  await summary.click();
  const cameraSummary = article.locator('summary').filter({ hasText: /^Camera · rinnovo inattivo/ });
  await expect(article.getByRole('checkbox', { name: 'Deposita tutta Camera', exact: true })).toBeChecked();
  await expect(cameraSummary.locator('..')).toHaveJSProperty('open', false);
  await expect(article.getByRole('checkbox', { name: 'Deposita tutta Senato', exact: true })).toBeDisabled();
  await wholeTree.click();
  await filingConfirmation(page).getByRole('button', { name: 'Rimuovi depositi', exact: true }).click();
  await expect(wholeTree).toHaveJSProperty('indeterminate', false);
  expect(await savedLocations()).toEqual(senate);
  expect((await draft(page)).lawSettings[law].placements).toEqual(scenario.lawSettings[law].placements);
});

test('field toggletips explain scenario settings and work with keyboard and narrow screens', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  const tip = (label: string) => page.getByRole('button', { name: `Aiuto per ${label}`, exact: true });
  const panel = page.locator('[popover]:popover-open');
  const abstentionQuotaTip = page.locator('summary')
    .filter({ hasText: /^Astensione e voti non validi/ })
    .locator('..')
    .getByRole('button', { name: 'Aiuto per Quota (%)', exact: true });
  const referenceLabel = 'Riferimento nazionale (%)';
  const desktopTip = page.locator('.subject-header').filter({ has: tip(referenceLabel) }).getByRole('button');
  await desktopTip.press('Enter');
  await expect(panel).toContainText(/voti validi.*M02.*campo vuoto/);
  await page.keyboard.press('Escape');
  await expect(panel).toHaveCount(0);
  await expect(desktopTip).toBeFocused();

  await page.getByRole('button', { name: /^Opzioni lista/ }).first().click();
  await open(page, /^Riferimenti avanzati/);
  await tip('Moltiplicatore nazionale comune (adimensionale)').click();
  await expect(panel).toContainText('livello nazionale');
  await tip('Moltiplicatore locale comune (adimensionale)').click();
  await expect(panel).toContainText('da comune a comune');
  await tip('Moltiplicatore locale comune (adimensionale)').click();
  await expect(panel).toHaveCount(0);

  await open(page, /^Impostazioni avanzate dello scenario$/);
  await tip('Data di riferimento').click();
  await expect(panel).toContainText(/risultati storici e i sondaggi/);
  await page.getByLabel('Data di riferimento', { exact: true }).click();
  await expect(panel).toHaveCount(0);
  await open(page, /^Astensione e voti non validi/);
  await abstentionQuotaTip.click();
  await expect(panel).toContainText(/elettori.*M02.*partecipazione storica/);

  await open(page, /^Identità dei candidati/); await open(page, /^Nuovo candidato$/);
  await tip('Data di nascita').click();
  await expect(panel).toContainText(/gennaio 1977.*spareggi/);
  await tip('Disponibile').click();
  await expect(panel).toContainText(/indica il motivo.*candidature già fissate/);
  await expect(page.getByRole('checkbox', { name: 'Disponibile', exact: true })).toBeChecked();

  await open(page, /^Componenti$/);
  await open(page, /^Ora! · Componente automatico$/);
  for (const [label, content] of [
    ['Profilo geografico', 'stesso valore in tutti i comuni'],
    ['SD profilo', 'incertezza sul profilo geografico'],
    ['SD innovazione locale', 'variazioni comunali'],
    ['SD innovazione nazionale', 'variazioni nazionali'],
  ]) {
    await tip(`${label} (log-rapporto)`).click();
    await expect(panel).toContainText(content);
  }

  await page.getByLabel('Generatore dei voti', { exact: true }).selectOption('M01'); await ready(page);
  await abstentionQuotaTip.click();
  await expect(panel).toContainText(/elettori.*M01.*partecipazione storica/);
  await page.keyboard.press('Escape');
  await page.setViewportSize({ width: 320, height: 660 });
  await expect(desktopTip).toBeHidden();
  const mobileTip = page.locator('.subject-reference').first().getByRole('button', { name: `Aiuto per ${referenceLabel}`, exact: true });
  await mobileTip.click();
  await expect(panel).toContainText(/voti validi.*M01.*campo vuoto/);
  expect(await panel.evaluate(el => {
    const { left, right, top, bottom } = el.getBoundingClientRect();
    return left >= 0 && right <= innerWidth && top >= 0 && bottom <= innerHeight;
  })).toBe(true);

  await tip('Numero di simulazioni').click();
  await expect(panel).toContainText(/10 simulazioni.*1\.000/);
});

test('candidate creation has no inferred gender, preserves assumed dates and supports edits/deletion', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/); await open(page, /^Identità dei candidati/); await open(page, /^Nuovo candidato$/);
  await expect(page.getByLabel('Genere', { exact: true })).toHaveValue('');
  await page.getByLabel('Nome candidato').fill('Candidata dichiarata');
  await page.getByLabel('Genere', { exact: true }).selectOption('female');
  await page.getByRole('button', { name: 'Salva candidato', exact: true }).click();
  const stored = await draft(page);
  expect(stored.candidates[0]).toMatchObject({ name: 'Candidata dichiarata', birthDate: '1977-01-01', birthDateOrigin: 'assumed' });
  await page.getByLabel('Data elezione', { exact: true }).fill('2028-09-25'); await page.getByLabel('Data elezione', { exact: true }).blur();
  expect((await draft(page)).candidates[0].birthDate).toBe('1977-01-01');
  await open(page, /^Candidata dichiarata$/);
  await page.getByRole('button', { name: 'Elimina identità e tutte le candidature' }).click();
  expect((await draft(page)).candidates).toEqual([]);
});

test('invalid imports and missing pins leave the draft and old keys intact; reset is explicit', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  const name = page.getByLabel('Nome scenario', { exact: true });
  await name.fill('Conservare'); await name.blur();
  await page.evaluate(() => localStorage.setItem('elezioni:politics:legacy', 'untouched'));
  const before = await draft(page);
  await page.getByLabel('Carica scenario', { exact: true }).setInputFiles({ name: 'old.json', mimeType: 'application/json', buffer: Buffer.from('{"schemaVersion":5,"kind":"old-politics"}') });
  await expect(page.locator('aside[aria-label="Stato dell\'applicazione"]')).toContainText('Scenario non caricato');
  expect(await draft(page)).toEqual(before);
  const invalid = createDefaultCommonPoliticsScenario();
  const changed = { ...invalid, name: 'Non applicare', data: { ...invalid.data, historical: { ...invalid.data.historical, uri: 'data/not-here.json' } } };
  await page.getByLabel('Carica scenario', { exact: true }).setInputFiles({ name: 'missing.json.gz', mimeType: 'application/gzip', buffer: Buffer.from(encodeScenario(changed, true)) });
  // File metadata is streamed while the selected model may still be fitting.
  await expect(page.locator('aside[aria-label="Stato dell\'applicazione"]')).toContainText('Dati esatti non disponibili', { timeout: 30_000 });
  expect(await draft(page)).toEqual(before);
  expect(await page.evaluate(() => localStorage.getItem('elezioni:politics:legacy'))).toBe('untouched');
  page.once('dialog', d => d.dismiss()); await page.getByRole('button', { name: 'Ripristina scenario predefinito' }).click();
  await expect(name).toHaveValue('Conservare');
  page.once('dialog', d => d.accept()); await page.getByRole('button', { name: 'Ripristina scenario predefinito' }).click();
  await expect(name).toHaveValue(authored.name);
});

test('mobile layout mounts expensive trees only on demand and permits keyboard editing', async ({ page }) => {
  await page.setViewportSize({ width: 390, height: 844 });
  const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
  await page.goto(`${base}/politics/editor`); await ready(page);
  expect(await page.locator('select').count()).toBeLessThan(50);
  await expect(page.getByLabel('Generatore dei voti')).toHaveCount(0);
  const name = page.getByLabel('Nome scenario', { exact: true }); await name.focus();
  await page.keyboard.press('ControlOrMeta+A'); await page.keyboard.type('Modifica tastiera'); await page.keyboard.press('Tab');
  expect((await draft(page)).name).toBe('Modifica tastiera');
  expect(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)).toBe(true);
  expect(errors).toEqual([]);
  await page.screenshot({ path: 'test-results/common-editor-mobile.png', fullPage: true });
  await page.screenshot({ path: 'test-results/common-editor-mobile-viewport.png' });
});

test('bonus declarations remain visible when inactive, reactivate, disclose replacement and clean up on deletion', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  // Empty coalitions still have declaration-based link eligibility; no invented list participation.
  for (const name of ['Accordo Camera', 'Accordo Senato', 'Alternativa Senato']) {
    await page.getByLabel('Nuova coalizione', { exact: true }).fill(name);
    await page.getByRole('button', { name: 'Aggiungi coalizione', exact: true }).click();
    const article = page.getByRole('article', { name, exact: true });
    await article.getByRole('button', { name: /^Opzioni coalizione/ }).click();
    await article.getByLabel(name === 'Accordo Camera' ? 'Senato' : 'Camera', { exact: true }).uncheck();
  }
  const camera = page.getByRole('article', { name: 'Accordo Camera', exact: true });
  const senato = page.getByRole('article', { name: 'Accordo Senato', exact: true });
  const option = await camera.getByLabel('Controparte Senato').getByRole('option', { name: 'Accordo Senato (coalizione)', exact: true }).getAttribute('value');
  await camera.getByLabel('Controparte Senato').selectOption(option!);
  await camera.getByRole('button', { name: 'Conferma collegamento', exact: true }).click();
  await expect(camera.getByText(/Esplicito attivo/)).toBeVisible();
  await camera.getByLabel('Senato', { exact: true }).check();
  await expect(camera.getByText(/Esplicito conservato, inattivo/)).toBeVisible();
  await expect(camera.getByText(/Automatico/)).toBeVisible();
  await expect(camera.getByLabel('Controparte Senato')).toHaveCount(0);
  await camera.getByLabel('Senato', { exact: true }).uncheck();
  await expect(camera.getByText(/Esplicito attivo/)).toBeVisible();
  const alternate = await camera.getByLabel('Controparte Senato').getByRole('option', { name: 'Alternativa Senato (coalizione)', exact: true }).getAttribute('value');
  await camera.getByLabel('Controparte Senato').selectOption(alternate!);
  await expect(camera.getByRole('status')).toContainText('Saranno sostituiti: Accordo Camera ↔ Accordo Senato');
  await camera.getByRole('button', { name: 'Conferma collegamento', exact: true }).click();
  expect((await draft(page)).lawSettings['politiche-reform-2026-v1'].bonusLinks).toHaveLength(1);
  const remove = camera.getByRole('button', { name: 'Elimina coalizione', exact: true });
  const confirmation = page.getByRole('dialog', { name: 'Eliminare la coalizione «Accordo Camera»?' });
  await remove.click();
  await expect(confirmation.getByRole('button', { name: 'Annulla', exact: true })).toBeFocused();
  await page.keyboard.press('Escape');
  await expect(confirmation).toBeHidden();
  await expect(remove).toBeFocused();
  expect((await draft(page)).lawSettings['politiche-reform-2026-v1'].bonusLinks).toHaveLength(1);

  await remove.click();
  await confirmation.getByRole('button', { name: 'Elimina coalizione', exact: true }).click();
  await expect(camera).toHaveCount(0);
  expect((await draft(page)).lawSettings['politiche-reform-2026-v1'].bonusLinks).toEqual([]);
  await expect(senato.getByRole('button', { name: /^Opzioni coalizione/ })).toBeFocused();
});

test('list deletion discloses fallback references, respects cancellation and removes the component disclosure', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  const name = 'Lista da eliminare';
  const addInput = page.getByLabel('Nuova lista', { exact: true });
  await addInput.fill(name);
  await page.getByRole('button', { name: 'Aggiungi lista', exact: true }).click();
  const list = page.getByRole('article', { name, exact: true });
  const listId = (await draft(page)).subjects.lists.find((row: { name: string }) => row.name === name).id;
  const fallbackId = (await draft(page)).memberships.find((row: { listId: string }) => row.listId === listId).newComponentId;

  await open(page, /^Impostazioni avanzate dello scenario$/);
  await open(page, /^Componenti$/);
  const componentTitle = /^Lista da eliminare · Componente automatico$/;
  await open(page, componentTitle);
  const component = page.locator('summary').filter({ hasText: componentTitle });
  const reference = page.getByLabel('Riferimento componente (%)', { exact: true });
  await reference.fill('10');
  await reference.blur();
  const before = await draft(page);

  await page.setViewportSize({ width: 390, height: 844 });
  await list.getByRole('button', { name: /^Opzioni lista/ }).click();
  const remove = list.getByRole('button', { name: 'Elimina lista', exact: true });
  await remove.click();
  const confirmation = page.getByRole('dialog', { name: `Eliminare la lista «${name}»?` });
  await expect(confirmation).toContainText('Verrà rimosso anche il componente proprio e il suo riferimento.');
  expect(await confirmation.evaluate(dialog => dialog.scrollWidth <= dialog.clientWidth)).toBe(true);
  await confirmation.getByRole('button', { name: 'Annulla', exact: true }).click();
  await expect(remove).toBeFocused();
  expect(await draft(page)).toEqual(before);

  await remove.click();
  await confirmation.getByRole('button', { name: 'Elimina lista', exact: true }).click();
  await expect(list).toHaveCount(0);
  await expect(component).toHaveCount(0);
  await expect(reference).toHaveCount(0);
  await expect(addInput).toBeFocused();
  const after = await draft(page);
  expect(after.newComponents).toEqual(before.newComponents.filter((row: { id: string }) => row.id !== fallbackId));
  expect(after.references).toEqual(before.references.filter((row: { subject: { id: string } }) => row.subject.id !== fallbackId));
});

test('Altre liste deactivation uses the shared dialog and focuses activation', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  const row = page.getByRole('article', { name: 'Altre liste', exact: true });
  const activate = row.getByRole('button', { name: 'Attiva Altre liste', exact: true });
  await activate.click();
  const activation = page.getByRole('dialog', { name: 'Attiva «Altre liste»' });
  await activation.getByRole('group', { name: 'Componenti del residuo' }).getByRole('checkbox').first().check();
  await activation.getByRole('button', { name: 'Annulla', exact: true }).click();
  await expect(activation).not.toBeVisible();
  await expect(activate).toBeFocused();
  await activate.click();
  const reopened = page.getByRole('dialog', { name: 'Attiva «Altre liste»' });
  await reopened.getByRole('group', { name: 'Componenti del residuo' }).getByRole('checkbox').first().check();
  await reopened.getByRole('button', { name: 'Attiva Altre liste', exact: true }).click();
  await row.getByRole('button', { name: /^Opzioni/ }).click();
  await row.getByRole('button', { name: 'Disattiva Altre liste', exact: true }).click();

  const confirmation = page.getByRole('dialog', { name: 'Disattivare «Altre liste»?' });
  await expect(confirmation).toContainText('La riattivazione non ripristina i riferimenti precedenti.');
  await confirmation.getByRole('button', { name: 'Conferma disattivazione', exact: true }).click();
  await expect(activate).toBeFocused();
});

test('coalition candidate trees prune empty Reform branches and keep Rosatellum paths', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  const coalition = page.getByRole('article', { name: 'Centrodestra', exact: true });
  const summary = (title: string) => coalition.locator('summary').and(coalition.getByText(title, { exact: true }));
  const firstSlot = coalition.getByRole('combobox', { name: 'Candidato 1', exact: true });

  await coalition.getByRole('button', { name: 'Opzioni coalizione Centrodestra', exact: true }).click();
  await summary('Candidati della coalizione').click();
  await summary('Camera').click();
  const territory = summary('Piemonte 1');
  await territory.click();
  await expect(territory.locator('..').locator(':scope > details > summary')).toHaveText(['Candidati']);
  await summary('Candidati').click();
  await expect(firstSlot).toBeVisible();
  await firstSlot.press('ArrowDown');
  const options = page.getByRole('listbox');
  await expect(options.getByRole('option', { name: 'Genera automaticamente' })).toBeVisible();
  await expect(options.getByRole('option', { name: 'Crea candidato' })).toHaveCount(0);
  await firstSlot.press('Escape');

  await page.getByRole('combobox', { name: 'Legge elettorale', exact: true }).selectOption('politiche-r-parity-v1');
  await ready(page);
  await summary('Candidati della coalizione').click();
  await summary('Camera').click();
  await summary('Collegio plurinominale Piemonte 1 - P01').click();
  await summary('Collegio uninominale Piemonte 1 - U01').click();
  await summary('Candidati').click();
  await expect(firstSlot).toBeVisible();
});

test('candidate trees retain sparse pins and explain disabled identities while filings become inactive', async ({ page }) => {
  let s = createDefaultCommonPoliticsScenario();
  s = createCandidate(s, { id: 'older', name: 'Identità eleggibile', gender: 'female', birthDate: '1970-01-01', availability: { kind: 'available' } });
  s = createCandidate(s, { id: 'young', name: 'Identità troppo giovane', gender: 'female', birthDate: '2020-01-01', availability: { kind: 'available' } });
  s = createCandidate(s, { id: 'unavailable', name: 'Identità indisponibile', gender: 'male', birthDate: '1970-01-01', availability: { kind: 'unavailable', reason: 'Rinuncia dichiarata' } });
  const location = s.lawSettings['politiche-reform-2026-v1'].filings.find(f => f.listId === 'fdi')!.locations.find(l => l.chamber === 'camera')!;
  s = upsertPlacement(s, 'politiche-reform-2026-v1', { id: 'pinned-four', candidateId: 'older', location, owner: { kind: 'list', id: 'fdi' }, role: 'ordinary', position: 4, affiliationListId: 'fdi' });
  await page.addInitScript(({ key, s }) => localStorage.setItem(key, JSON.stringify(s)), { key: politicsDraftKey, s });
  const seats = JSON.parse(await readFile(`static/${authored.data.lawAssets['politiche-reform-2026-v1'].seats.uri}`, 'utf8'));
  const college = seats.geography.colleges.find((c: { id: string }) => c.id === location.code);
  const territory = seats.geography.territories.find((t: { id: string }) => t.id === college.territoryId);
  await page.goto(`${base}/politics/editor`); await ready(page);
  const article = page.getByRole('article', { name: "Fratelli d'Italia", exact: true });
  const summary = (pattern: RegExp) => article.locator('summary').filter({ hasText: pattern }).first();
  const filingPath: ReturnType<typeof summary>[] = [];
  const openIn = async (pattern: RegExp) => {
    const branch = summary(pattern);
    await expect(branch.locator('.summary-count')).toHaveText('· 1 candidati fissati');
    filingPath.push(branch);
    await branch.click();
  };
  await article.getByRole('button', { name: /^Opzioni lista/ }).click();
  await openIn(/^Depositi e candidati/); await openIn(/^Camera(?: ·|$)/);
  await openIn(new RegExp(`^${territory.name.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}`));
  const collegeSummary = summary(new RegExp(`^${college.name.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}`));
  const collegeCheckbox = article.getByRole('checkbox', { name: `Deposita ${college.name}`, exact: true });
  await expect(collegeSummary.locator('..')).toHaveJSProperty('open', false);
  await expect(collegeCheckbox).toBeChecked();
  await expect(collegeCheckbox.locator('..')).toHaveAttribute('title', `Deposita in ${college.name}`);
  await openIn(new RegExp(`^${college.name.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}`));
  const candidates = summary(/^Candidati(?: ·|$)/);
  await expect(candidates.locator('.summary-count')).toHaveText('· 1 fissati');
  await expect(candidates.locator('.summary-count')).toHaveCSS('font-weight', '400');
  await candidates.click();
  const fourth = article.getByRole('combobox', { name: 'Candidato 4', exact: true });
  const options = page.getByRole('listbox');
  await expect(fourth).toHaveValue('Identità eleggibile');
  await article.getByRole('combobox', { name: 'Candidato 1', exact: true }).press('ArrowDown');
  await expect(options.getByRole('option', { name: /Identità troppo giovane/ })).toBeDisabled();
  await expect(options.getByRole('option', { name: /Identità troppo giovane/ })).toContainText('Età insufficiente');
  await expect(options.getByRole('option', { name: /Identità indisponibile/ })).toBeDisabled();
  await expect(options.getByRole('option', { name: /Identità indisponibile/ })).toContainText('Rinuncia dichiarata');
  await expect(options.getByRole('option', { name: /Identità eleggibile/ })).toBeDisabled();
  await page.keyboard.press('Escape');
  await expect(article.getByRole('checkbox', { name: 'Deposita tutta Camera', exact: true })).toHaveJSProperty('indeterminate', true);
  await collegeCheckbox.click();
  const confirmation = filingConfirmation(page);
  await expect(confirmation).toHaveAccessibleDescription(`Stai rimuovendo il deposito di Fratelli d'Italia in ${college.name}. La modifica cambierà 1 collegio`);
  await confirmation.getByRole('button', { name: 'Rimuovi depositi', exact: true }).click();
  expect((await draft(page)).lawSettings['politiche-reform-2026-v1'].placements).toMatchObject([{ position: 4, candidateId: 'older' }]);
  await expect(article.getByText('Fissato, inattivo', { exact: true })).toBeVisible();
  await fourth.press('ArrowDown');
  await options.getByRole('option', { name: 'Genera automaticamente' }).click();
  await expect(fourth).toHaveValue('Genera automaticamente');
  expect((await draft(page)).lawSettings['politiche-reform-2026-v1'].placements).toEqual([]);
  expect((await draft(page)).candidates).toHaveLength(3);
  for (const branch of filingPath) await expect(branch.locator('.summary-count')).toHaveCount(0);
  await expect(candidates).toHaveText('Candidati');
});

test('candidate picker searches and creates atomically with cancellation and focus return', async ({ page }) => {
  const s = createCandidate(selectLaw(createDefaultCommonPoliticsScenario(), 'politiche-r-parity-v1'), {
    id: 'existing', name: 'Ada Esistente', gender: 'female', birthDate: '1970-01-01', availability: { kind: 'available' },
  });
  await page.addInitScript(({ key, s }) => localStorage.setItem(key, JSON.stringify(s)), { key: politicsDraftKey, s });
  await page.goto(`${base}/politics/editor`); await ready(page);
  const coalition = page.getByRole('article', { name: 'Centrodestra', exact: true });
  const summary = (title: string) => coalition.locator('summary').and(coalition.getByText(title, { exact: true }));
  await coalition.getByRole('button', { name: 'Opzioni coalizione Centrodestra', exact: true }).click();
  for (const title of ['Candidati della coalizione', 'Camera', 'Collegio plurinominale Piemonte 1 - P01', 'Collegio uninominale Piemonte 1 - U01', 'Candidati']) {
    await summary(title).click();
  }

  const slot = coalition.getByRole('combobox', { name: 'Candidato 1', exact: true });
  const options = page.getByRole('listbox');
  await slot.fill('esIST');
  await expect(options.getByRole('option', { name: 'Ada Esistente' })).toBeVisible();
  await expect(options.getByRole('option', { name: 'Genera automaticamente' })).toHaveCount(0);
  await slot.press('Enter');
  await expect(slot).toHaveValue('Ada Esistente');
  const before = await draft(page);
  const previousPin = before.lawSettings['politiche-r-parity-v1'].placements[0];
  expect(previousPin).toMatchObject({ candidateId: 'existing', position: 1, role: 'uninominal' });

  await slot.fill('Non corrisponde');
  await expect(options.getByRole('status')).toHaveText('Nessuna opzione trovata');
  await slot.press('Escape');
  await expect(options).toBeHidden();
  await expect(slot).toHaveValue('Ada Esistente');
  expect(await draft(page)).toEqual(before);

  const dialog = page.getByRole('dialog', { name: 'Crea candidato' });
  const name = dialog.getByRole('textbox', { name: 'Nome candidato' });
  await slot.fill('Nuova');
  await expect(options.getByRole('option', { name: 'Crea candidato' })).toBeVisible();
  await slot.press('Enter');
  await expect(dialog).toBeVisible();
  await expect(name).toBeFocused();
  await name.fill('Da scartare');
  await page.keyboard.press('Escape');
  await expect(dialog).toBeHidden();
  await expect(slot).toBeFocused();
  await expect(slot).toHaveValue('Ada Esistente');
  expect(await draft(page)).toEqual(before);

  await slot.press('ArrowDown');
  await options.getByRole('option', { name: 'Crea candidato' }).click();
  await expect(name).toHaveValue('');
  const desktopViewport = page.viewportSize()!;
  await page.setViewportSize({ width: 375, height: 320 });
  await expect(dialog).toBeInViewport({ ratio: 1 });
  expect(await dialog.evaluate(element => element.scrollWidth <= element.clientWidth)).toBe(true);
  await dialog.getByRole('button', { name: 'Annulla' }).click();
  await expect(dialog).toBeHidden();
  await expect(slot).toBeFocused();
  await page.setViewportSize(desktopViewport);

  await slot.press('ArrowDown');
  await options.getByRole('option', { name: 'Crea candidato' }).click();
  await name.fill('Teresa Nuova');
  await dialog.getByRole('combobox', { name: 'Genere' }).selectOption('female');
  const birthDate = dialog.getByLabel('Data di nascita', { exact: true });
  await birthDate.fill('2020-01-01');
  const save = dialog.getByRole('button', { name: 'Salva candidato' });
  await save.click();
  await expect(dialog.getByRole('alert')).toHaveText('Età insufficiente per la camera');
  await expect(dialog).toBeVisible();
  await expect(name).toHaveValue('Teresa Nuova');
  expect(await draft(page)).toEqual(before);

  await birthDate.fill('1970-01-01');
  await save.click();
  await expect(dialog).toBeHidden();
  await expect(slot).toBeFocused();
  await expect(slot).toHaveValue('Teresa Nuova');
  const after = await draft(page);
  expect(after.candidates).toHaveLength(2);
  const created = after.candidates[1];
  expect(created).toMatchObject({ name: 'Teresa Nuova', birthDate: '1970-01-01' });
  expect(after.lawSettings['politiche-r-parity-v1'].placements).toEqual([{ ...previousPin, candidateId: created.id }]);

  await page.setViewportSize({ width: 375, height: 800 });
  await coalition.getByRole('button', { name: 'Mostra opzioni per Candidato 1' }).click();
  await expect(options.getByRole('option', { name: 'Teresa Nuova' })).toBeVisible();
  const inputBox = (await slot.boundingBox())!;
  const popupBox = (await options.boundingBox())!;
  expect(Math.abs(popupBox.x - inputBox.x)).toBeLessThan(8);
  expect(popupBox.x).toBeGreaterThanOrEqual(0);
  expect(popupBox.x + popupBox.width).toBeLessThanOrEqual(375);
});

test('pools require at least two members when created and edited', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/);
  await open(page, /^Raggruppamento dei componenti/);

  const initialDraft = await draft(page);
  const name = 'Raggruppamento di prova';
  const components = ['fdi', 'fi-pdl', 'lega'].map(id => authored.subjects.components.find(c => c.id === id)!);
  const trigger = page.getByRole('button', { name: 'Crea raggruppamento', exact: true });
  const dialog = page.getByRole('dialog', { name: 'Crea raggruppamento' });
  const confirm = dialog.getByRole('button', { name: 'Crea raggruppamento', exact: true });
  const nameInput = dialog.getByLabel('Nome raggruppamento');
  const picker = dialog.getByRole('combobox', { name: 'Aggiungi componente al raggruppamento' });
  const add = dialog.getByRole('button', { name: 'Aggiungi componente al raggruppamento', exact: true });
  const remove = (member: string) => dialog.getByRole('button', { name: `Rimuovi ${member} dal raggruppamento`, exact: true });
  async function addMember(member: string) {
    await picker.fill(member);
    await dialog.getByRole('option', { name: member, exact: true }).click();
    await add.click();
  }

  await trigger.click();
  await nameInput.fill(name);
  await expect(confirm).toBeDisabled();
  await addMember(components[0].name);
  await expect(confirm).toBeDisabled();
  await dialog.getByRole('button', { name: 'Annulla', exact: true }).click();
  await expect(dialog).toBeHidden();
  expect(await draft(page)).toEqual(initialDraft);

  await trigger.click();
  await expect(nameInput).toHaveValue('');
  await expect(remove(components[0].name)).toHaveCount(0);
  await addMember(components[0].name);
  await addMember(components[1].name);
  await expect(confirm).toBeDisabled();
  await nameInput.fill(name);
  await expect(confirm).toBeEnabled();
  await remove(components[0].name).click();
  await expect(confirm).toBeDisabled();
  await addMember(components[0].name);
  await addMember(components[2].name);
  expect(await draft(page)).toEqual(initialDraft);
  await confirm.click();

  await expect(dialog).toBeHidden();
  const poolSummary = page.locator('summary').filter({ hasText: `${name} ·` });
  const pool = poolSummary.locator('..');
  await expect(pool).toHaveAttribute('open', '');
  await expect(poolSummary).toHaveText(`${name} · 3 componenti`);
  const saved = await draft(page);
  const id = saved.subjects.components.find((c: { name: string }) => c.name === name).id;
  expect(saved.history.pooling).toEqual([
    ...authored.history.pooling, { id, members: [components[1].id, components[0].id, components[2].id] }
  ]);

  await pool.getByRole('button', { name: `Rimuovi ${components[2].name} dal raggruppamento`, exact: true }).click();
  await expect(poolSummary).toHaveText(`${name} · 2 componenti`);
  for (const component of components.slice(0, 2)) {
    await expect(pool.getByRole('button', { name: `Rimuovi ${component.name} dal raggruppamento`, exact: true })).toBeDisabled();
  }
  expect((await draft(page)).history.pooling).toEqual([
    ...authored.history.pooling, { id, members: [components[1].id, components[0].id] }
  ]);
  await pool.getByRole('button', { name: 'Rimuovi raggruppamento', exact: true }).click();
  await expect(poolSummary).toHaveCount(0);
  expect((await draft(page)).history.pooling).toEqual(authored.history.pooling);
});

test('component disclosures follow effective filings and the renewed chamber', async ({ page }) => {
  let scenario = createDefaultCommonPoliticsScenario();
  scenario = setMembershipLock(scenario, 'fdi', false);
  scenario = setMembers(scenario, 'fdi', 'senato', []);
  scenario = setFilings(scenario, scenario.selection.scrutiny.id, 'ora', []);
  scenario = setRenewal(scenario, 'senato');
  scenario = { ...scenario, modelSettings: { ...scenario.modelSettings,
    M02: { ...scenario.modelSettings.M02, forecastScale: 0 } } };
  await page.addInitScript(({ key, scenario }) => localStorage.setItem(key, JSON.stringify(scenario)), { key: politicsDraftKey, scenario });
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/);
  await open(page, /^Componenti$/);
  const automatic = page.locator('summary').filter({ hasText: /^Fratelli d'Italia · Componente automatico$/ });
  const historical = page.locator('summary').filter({ hasText: /^Fratelli d'Italia$/ });
  await expect(historical).toHaveCount(0);
  await expect(page.locator('summary').filter({ hasText: /^Ora! · Componente automatico$/ })).toHaveCount(0);
  await automatic.click();
  const component = automatic.locator('..');
  await expect(component.getByLabel('SD profilo (log-rapporto)', { exact: true })).toBeVisible();
  await expect(component.getByLabel(/SD innovazione/)).toHaveCount(0);
  await expect(component.getByLabel('Riferimento componente (%)', { exact: true })).toBeEditable();
  await component.locator('summary').filter({ hasText: /^Riferimenti avanzati/ }).click();
  await expect(component.getByLabel('Riferimento componente Senato (%)', { exact: true })).toBeEditable();
  await expect(component.getByLabel('Riferimento componente Camera (%)', { exact: true })).toBeEditable();
  await page.getByRole('combobox', { name: 'Camere da rinnovare', exact: true }).selectOption('camera');
  await expect(historical).toBeVisible();
  await expect(automatic).toHaveCount(0);
});

test('advanced controls edit source membership and model-specific fallback without losing inactive values', async ({ page }) => {
  await page.goto(`${base}/politics/editor`); await ready(page);
  await open(page, /^Impostazioni avanzate dello scenario$/);
  await open(page, /^Raggruppamento dei componenti/);
  const poolSummary = page.locator('summary').filter({ hasText: /^historical-rest ·/ });
  await poolSummary.click();
  const firstPoolMember = authored.history.pooling.find(p => p.id === 'historical-rest')!.members[0];
  const firstPoolMemberName = authored.subjects.components.find(c => c.id === firstPoolMember)!.name;
  await expect(poolSummary.locator('..').getByRole('button', {
    name: `Rimuovi ${firstPoolMemberName} dal raggruppamento`, exact: true
  })).toBeVisible();
  await open(page, /^Componenti$/);
  const componentTitle = /^Ora! · Componente automatico$/;
  await expect(page.locator('summary').filter({ hasText: /^Fratelli d'Italia · Componente automatico$/ })).toHaveCount(0);
  await open(page, /^Fratelli d'Italia$/);
  const historicalComponent = page.locator('summary').filter({ hasText: /^Fratelli d'Italia$/ }).locator('..');
  await expect(historicalComponent.getByLabel('Riferimento componente (%)', { exact: true })).toHaveCount(0);
  await open(page, componentTitle);
  await page.getByLabel('SD profilo (log-rapporto)', { exact: true }).fill('0.7'); await page.getByLabel('SD profilo (log-rapporto)', { exact: true }).blur();
  expect((await draft(page)).newComponents.find((c: { id: string }) => c.id === 'new:ora').fallback.M02.profileSd).toBe(0.7);
  await page.getByLabel('Generatore dei voti', { exact: true }).selectOption('M01'); await ready(page);
  await open(page, /^Componenti$/); await open(page, componentTitle);
  await expect(page.getByText(/M01 usa il profilo regionale/)).toBeVisible();
  await expect(page.getByLabel('SD profilo (log-rapporto)', { exact: true })).toHaveCount(0);
  expect((await draft(page)).newComponents.find((c: { id: string }) => c.id === 'new:ora').fallback.M02.profileSd).toBe(0.7);
  await open(page, /^Fratelli d'Italia$/);
  const historyReference = historicalComponent.getByLabel('Riferimento componente (%)', { exact: true });
  await historyReference.fill('25'); await historyReference.blur();
  expect((await draft(page)).references).toContainEqual(expect.objectContaining({
    subject: { kind: 'component', id: 'fdi' }, mean: 0.25, appliesTo: ['M01']
  }));
  await open(page, /^Articolo 1$/);
  await expect(page.locator('summary').filter({ hasText: /^Articolo 1$/ }).locator('..')
    .getByLabel('Riferimento componente (%)', { exact: true })).toHaveCount(0);
  await open(page, /^Componenti delle fonti storiche$/);
  const historical = JSON.parse(await readFile(`static/${authored.data.historical.uri}`, 'utf8')) as {
    payload: {
      choices: { id: string; eventId: string; label: string }[];
      polls: { id: string; surveyId: string; date: string; normalized: { label: string; other: boolean }[] }[];
    };
  };
  const choice = authored.history.sourceMemberships.find(r => r.sourceId === 'camera-2008')!;
  const sourceChoices = historical.payload.choices.filter(row => row.eventId === choice.sourceId);
  const choiceIndex = sourceChoices.findIndex(row => row.id === choice.choiceId);
  expect(choiceIndex).toBeGreaterThanOrEqual(0);
  const optionLabel = sourceChoices[choiceIndex].label;
  const source = page.locator('.source-election').filter({
    has: page.locator(':scope > details > summary').filter({ hasText: /camera-2008/ })
  });
  const sourceSummary = source.locator(':scope > details > summary');
  await expect(sourceSummary).toContainText('ELEZIONE');
  await sourceSummary.click();
  const optionSummary = source.getByText(optionLabel, { exact: true });
  await optionSummary.click();
  const memberId = choice.members[0];
  const memberName = authored.subjects.components.find(c => c.id === memberId)?.name ?? memberId;
  await source.getByRole('button', { name: `Rimuovi membro ${memberName}`, exact: true }).click();
  expect((await draft(page)).history.sourceMemberships.find((r: { choiceId: string }) => r.choiceId === choice.choiceId).members).toEqual([]);
  const poll = historical.payload.polls.find(p => p.id === 'pcm-14338-q1')!;
  const label = poll.normalized.find(option => !option.other)!.label;
  const pollChoiceId = `poll:${poll.id}:${label}`;
  const pollMembership = authored.history.sourceMemberships.find(row => row.choiceId === pollChoiceId)!;
  const pollMember = authored.subjects.components.find(c => c.id === pollMembership.members[0])!;
  const pollTitle = `SONDAGGIO · ${poll.date} · ${poll.surveyId}`;
  const pollSource = page.locator('.source-poll').filter({ has: page.getByText(pollTitle, { exact: true }) });
  await pollSource.getByText(pollTitle, { exact: true }).click();
  await pollSource.getByText(label, { exact: true }).click();
  await pollSource.getByRole('button', { name: `Rimuovi membro ${pollMember.name}`, exact: true }).click();
  expect((await draft(page)).history.sourceMemberships.find((row: { choiceId: string }) => row.choiceId === pollChoiceId).members)
    .toEqual(pollMembership.members.slice(1));
  await open(page, /^Elettorato/);
  await expect(page.getByText(/età minima 18 anni/)).toBeVisible();
});


test('explicit worker requests retain CPU choices and expose memory warnings', async ({ page }) => {
    await page.addInitScript(() => { Object.defineProperty(navigator, 'hardwareConcurrency', { get: () => 28 }); Object.defineProperty(navigator, 'deviceMemory', { get: () => 64 }); });
    await page.goto(`${process.env.BASE_PATH ?? ''}/politics/editor`); await waitForPoliticsReady(page);
    await page.getByText('Impostazioni avanzate della simulazione', { exact: true }).click();
    await page.getByRole('combobox', { name: 'Worker richiesti', exact: true }).selectOption('fixed');
    const workers = page.getByLabel('Numero di worker richiesti', { exact: true });
    await expect(workers).toBeVisible();
    await workers.fill('26');
    await workers.blur();
    await waitForPoliticsReady(page);
    await expect(page.locator('.worker-warning')).toContainText('riducendo il numero di worker');
    await expect(workers).toHaveValue('26');
});
