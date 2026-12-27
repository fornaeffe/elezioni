import { test, expect } from '../fixtures/editor-preparation';
import { seedPresentationSession } from '../fixtures/presentation-session';
import { currentArchive, currentBrowserSession } from '../fixtures/current-browser-session';
import { statisticalResult } from '../fixtures/statistical-result';
import { createDefaultCommonPoliticsScenario } from '../../src/lib/politics/scenario/defaults';
import { candidateCatalogue, candidateOutcomes, fixedCandidates } from '../../src/lib/politics/candidate-results';
import { REFORM, type PoliticsScenario } from '../../src/lib/politics/scenario/schema';
import type { Mutable } from '../fixtures/common-politics-input';

test('named candidate detail is lazy, searchable, retains selection and disappears for generated-only results', async ({ page }) => {
  const fit = await currentBrowserSession(), scenario = createDefaultCommonPoliticsScenario() as Mutable<PoliticsScenario>;
  const list = scenario.subjects.lists[0];
  const location = scenario.lawSettings[REFORM].filings.find(f => f.listId === list.id)!.locations.find(l => l.chamber === 'camera')!;
  scenario.candidates = ['Anna Verdi', 'Maria Rossi'].map((name, i) => ({ id: `test-person-${i}`, name,
    birthDate: '1970-01-01', birthDateOrigin: 'declared', gender: 'female', availability: { kind: 'available' } }));
  scenario.lawSettings[REFORM].placements = scenario.candidates.map((c, i) => ({ id: `test-pin-${i}`, candidateId: c.id,
    location, owner: { kind: 'list', id: list.id }, position: i * 2 + 1, affiliationListId: list.id, role: 'ordinary' }));
  const people = fixedCandidates(scenario, scenario.lawSettings[REFORM].placements, () => 'Collegio di prova');
  const archive = statisticalResult(fit.scenario, 4);
  const catalogue = candidateCatalogue(people);
  const outcomes = candidateOutcomes(people.flatMap((p, index) => Array.from({ length: index ? 3 : 4 }, (_, i) => ({
    simulation: i + 1, candidate: p.id, outcome: index && i < 2 ? 1 as const : 0 as const,
    slots: [{ slot: p.slots[0], outcome: index && i < 2 ? 1 as const : 0 as const }]
  }))));
  archive.result.tables.push(...[catalogue, outcomes].map(t => ({ ...t, rows: t.rows.map(r => t.columns.map(c => r[c] ?? null)) })));
  await page.addInitScript(() => {
    (window as any).candidateRequests = 0;
    let failFirst = true;
    const send = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function(message: any, options?: any) {
      if (message.action === 'statistics-candidates') {
        (window as any).candidateRequests++;
        if (failFirst) {
          failFirst = false;
          queueMicrotask(() => this.dispatchEvent(new MessageEvent('message', { data: {
            type: 'result-service', requestId: message.requestId, ok: false,
            error: { code: 'CANDIDATE_TEST_ERROR', message: 'Synthetic candidate query failure' }
          } })));
          return;
        }
      }
      send.call(this, message, options);
    };
  });
  await page.goto(`${process.env.BASE_PATH ?? ''}/politics`);
  await seedPresentationSession(page, { ...currentArchive(archive, fit), presentationScenario: scenario });
  const section = page.getByRole('region', { name: 'Risultati per candidato', exact: true });
  await expect(section).toBeVisible();
  expect(await page.evaluate(() => (window as any).candidateRequests)).toBe(0);
  expect(await section.evaluate(node => {
    const previous = [...document.querySelectorAll('details[role=region]')].find(e => e.getAttribute('aria-label') === 'Eletti per collegio o circoscrizione');
    return !!previous && !!(previous.compareDocumentPosition(node) & Node.DOCUMENT_POSITION_FOLLOWING);
  })).toBe(true);
  await section.locator(':scope > summary').click();
  await expect(section.getByRole('alert')).toContainText('Impossibile calcolare i risultati dei candidati');
  await section.getByText('Dettagli dell’errore', { exact: true }).click();
  await expect(section.locator('pre')).toContainText('CANDIDATE_TEST_ERROR');
  await section.locator(':scope > summary').click();
  await section.locator(':scope > summary').click();
  await expect(section.getByRole('heading', { name: 'Anna Verdi' })).toBeVisible();
  await expect(section.locator('.overall')).toContainText('0%');
  const picker = section.getByRole('combobox', { name: 'Candidato', exact: true });
  await picker.fill('Rossi');
  await page.getByRole('option', { name: /Maria Rossi/ }).click();
  await expect(section.getByRole('heading', { name: 'Maria Rossi' })).toBeVisible();
  await expect(section.locator('.overall')).toContainText('50%–75%');
  await expect(section.getByRole('status')).toContainText('Esiti sconosciuti: 1');
  expect(await page.evaluate(() => (window as any).candidateRequests)).toBe(2);
  await section.locator(':scope > summary').click();
  await section.locator(':scope > summary').click();
  await expect(section.getByRole('heading', { name: 'Maria Rossi' })).toBeVisible();
  await page.setViewportSize({ width: 390, height: 844 });
  await section.scrollIntoViewIfNeeded();
  expect(await section.evaluate(node => node.getBoundingClientRect().right <= innerWidth &&
    node.querySelector('.table-scroll')!.clientWidth <= node.clientWidth)).toBe(true);
  const empty = candidateCatalogue([]);
  archive.result.tables = archive.result.tables.filter(t => t.name !== catalogue.name && t.name !== outcomes.name);
  archive.result.tables.push({ ...empty, rows: [] });
  scenario.candidates = []; scenario.lawSettings[REFORM].placements = [];
  await seedPresentationSession(page, { ...currentArchive(archive, fit), presentationScenario: scenario });
  await expect(page.getByRole('region', { name: 'Parlamento', exact: true })).toBeVisible();
  await expect(section).toHaveCount(0);
});
