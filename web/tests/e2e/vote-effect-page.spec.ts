import { expect, test, type BrowserContext, type Page } from '@playwright/test';
import { readFile } from 'node:fs/promises';
import { commonPoliticsFixture } from '../fixtures/common-politics-input';
import { voteEffectPageFixture } from '../fixtures/vote-effect-page-input';
import { REFORM, ROSATELLUM } from '../../src/lib/politics/scenario/schema';
import { locationKey } from '../../src/lib/politics/scenario/validation';
import { inspectVoteEffectScenario } from '../../src/lib/politics/vote-effect/inspection';
import { voteEffectCounterparts } from '../../src/lib/politics/vote-effect/geography';
import { politicsDraftKey } from '../../src/lib/politics/files/draft';
import { voteEffectPageKey } from '../../src/lib/politics/vote-effect/page-model';

const base = process.env.BASE_PATH ?? '', route = `${base}/politics/vote-effect/`;
test.setTimeout(120000);
async function observe(context: BrowserContext) {
  await context.addInitScript(() => {
    const probe = { actions: [] as string[], terminated: 0 };
    (window as unknown as { __voteEffectProbe: typeof probe }).__voteEffectProbe = probe;
    const post = Worker.prototype.postMessage, terminate = Worker.prototype.terminate;
    Worker.prototype.postMessage = function(message: unknown, options?: Transferable[] | StructuredSerializeOptions) {
      const m = message as { type?: string; action?: string };
      if (m?.type === 'vote-effect-task') probe.actions.push(m.action ?? '');
      return post.call(this, message, Array.isArray(options) ? { transfer: options } : options ?? {});
    };
    Worker.prototype.terminate = function() { probe.terminated++; return terminate.call(this); };
  });
}
const probe = (page: Page) => page.evaluate(() => (window as unknown as { __voteEffectProbe: { actions: string[]; terminated: number } }).__voteEffectProbe);
const calculations = async (page: Page) => (await probe(page)).actions.filter(a => ['prepare', 'start', 'resume'].includes(a));
async function scenarioRoutes(context: BrowserContext, f: Awaited<ReturnType<typeof commonPoliticsFixture>>) {
  await context.route('**/constructed/*.json', r => {
    const id = decodeURIComponent(new URL(r.request().url()).pathname.split('/').at(-1)!.replace(/\.json$/, ''));
    const bytes = f.bytes.get(id); return bytes ? r.fulfill({ contentType: 'application/json', body: Buffer.from(bytes) }) : r.abort();
  });
  await context.route('**/data/reform-2026/fast-share/*.gz', r => {
    const bytes = f.original.files.get(new URL(r.request().url()).pathname.split('/').at(-1)!);
    return bytes ? r.fulfill({ contentType: 'application/octet-stream', body: Buffer.from(bytes) }) : r.abort();
  });
}
async function importScenario(page: Page, scenario: unknown) {
  await page.getByLabel('Importa scenario politico', { exact: true }).setInputFiles({ name: 'scenario.json', mimeType: 'application/json', buffer: Buffer.from(JSON.stringify(scenario)) });
  await expect(page.getByRole('button', { name: 'Avvia analisi', exact: true })).toBeEnabled();
}

for (const [law, model] of [[REFORM, 'M01'], [REFORM, 'M02'], [ROSATELLUM, 'M01'], [ROSATELLUM, 'M02']] as const)
  test(`standalone page ${law}/${model}: own N, view-only changes, saved refresh and CSV`, async ({ page, context }, testInfo) => {
    const errors: string[] = []; page.on('pageerror', e => errors.push(e.message));
    await observe(context);
    const f = await commonPoliticsFixture(law, model); f.scenario.execution.workers = { kind: 'fixed', count: 1 };
    await scenarioRoutes(context, f);
    const inspected = await inspectVoteEffectScenario(f.scenario, f.readers);
    const camera = inspected.catalogue.destinations.find(d => d.location.chamber === 'camera')!;
    const counterparts = voteEffectCounterparts(inspected.catalogue, camera.location), senate = counterparts.candidates[0];
    expect(senate).toBeTruthy();
    expect((await page.goto(route))?.status()).toBe(200);
    await expect(page.getByRole('heading', { name: 'Effetto del voto', exact: true })).toBeVisible();
    await expect(page.getByRole('button', { name: 'Usa lo scenario corrente', exact: true })).toBeEnabled();
    expect(await calculations(page)).toEqual([]);
    await importScenario(page, f.scenario);
    expect(await calculations(page)).toEqual([]);
    await expect(page.getByLabel('Numero di simulazioni dell’analisi', { exact: true })).toHaveValue('1000');
    await expect(page.getByLabel('Rami dell’intervento', { exact: true })).toHaveValue('joint');
    await page.getByLabel('Collegio Camera', { exact: true }).selectOption(locationKey(camera.location));
    if (counterparts.suggested) await expect(page.getByLabel('Collegio Senato', { exact: true })).toHaveValue(locationKey(counterparts.suggested));
    else await page.getByLabel('Collegio Senato', { exact: true }).selectOption(locationKey(senate.location));
    await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('2');
    await page.getByLabel('Scelta dell’incremento', { exact: true }).selectOption('manual');
    await page.getByLabel('Incremento manuale h', { exact: true }).selectOption('1');
    await page.getByRole('button', { name: 'Stima h senza simulazioni', exact: true }).click();
    await expect(page.getByText(/^Stima centrale preliminare:/)).toBeVisible();
    expect(await calculations(page)).toEqual(['prepare']);
    expect(new URL(page.url()).searchParams.get('analysis')).toBeNull();
    await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('3');
    expect(await calculations(page)).toEqual(['prepare']);
    await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('2');
    await page.getByRole('button', { name: 'Avvia analisi', exact: true }).click();
    const results = page.getByRole('region', { name: 'Risultati · ' + f.scenario.name, exact: true });
    await expect(results).toContainText('2/2 simulazioni confrontate', { timeout: 60000 });
    expect(await calculations(page)).toEqual(['prepare', 'start']);
    expect(new URL(page.url()).searchParams.get('analysis')).toBeTruthy();
    const before = (await probe(page)).actions;
    await page.getByLabel('Ambito dei risultati', { exact: true }).selectOption('national:camera');
    await page.getByLabel('Lista votata', { exact: true }).selectOption({ index: 1 });
    await page.getByText('Valutazioni personali degli eletti', { exact: true }).click();
    const rating = page.getByRole('combobox', { name: /^Valutazione / }).first(); await rating.selectOption('2');
    await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('3');
    expect((await probe(page)).actions).toEqual(before);
    await expect(results).toContainText('2/2 simulazioni confrontate');
    if (law === REFORM && model === 'M01') await results.screenshot({ path: testInfo.outputPath('desktop-results.png') });
    const fileEvent = page.waitForEvent('download'); await page.getByRole('button', { name: 'Scarica analisi CSV', exact: true }).click();
    const file = await fileEvent, csv = await readFile((await file.path())!, 'utf8'); expect(csv).toContain('Effetti sui seggi'); expect(csv).toContain('Simulazioni richieste');
    await page.reload();
    await expect(results).toContainText('2/2 simulazioni confrontate', { timeout: 30000 });
    expect(await calculations(page)).toEqual([]);
    await expect(page.getByLabel('Numero di simulazioni dell’analisi', { exact: true })).toHaveValue('3');
    await page.getByText('Valutazioni personali degli eletti', { exact: true }).click(); await expect(rating).toHaveValue('2');
    await page.getByText('Diagnostica delle simulazioni', { exact: true }).click();
    await page.getByRole('button', { name: 'Dettagli dei confronti', exact: true }).click(); await expect(results).toContainText('2 ID salvati');
    const closed = (await probe(page)).terminated;
    await page.getByRole('link', { name: 'Home', exact: true }).click();
    await expect.poll(async () => (await probe(page)).terminated).toBeGreaterThan(closed);
    expect(errors).toEqual([]);
  });

async function fakeWorker(context: BrowserContext, mode: 'cancel' | 'quota' | 'missing') {
  const f = await voteEffectPageFixture(5, 1), full = await voteEffectPageFixture(5, 5);
  const body = `const fixture = ${JSON.stringify({ partial: f.view, full: full.view, catalogue: f.catalogue })};
    let record = structuredClone(fixture.partial), pending, temporary = false, created = false;
    const reply = (m, data) => self.postMessage({type:'vote-effect-task',requestId:m.requestId,ok:true,data});
    const error = (m, code, message) => self.postMessage({type:'vote-effect-task',requestId:m.requestId,ok:false,error:{code,message,name:'OperationError'}});
    const progress = (m, phase, completed) => self.postMessage({type:'vote-effect-task',requestId:m.requestId,progress:{phase,completed,total:5,elapsedMs:1,persistence:temporary?'temporary':'persistent'}});
    self.onmessage = ({data:m}) => {
      if(m.action==='index') return reply(m, created?[{id:record.id,name:record.request.snapshot.scenario.name,law:record.layout.law,phase:record.phase,requested:5,processed:record.statistics.processed,planningCompleted:5,updatedAt:record.updatedAt}]:[]);
      if(m.action==='inspect') return reply(m,{snapshot:record.request.snapshot,catalogue:fixture.catalogue});
      if(m.action==='prepare') return reply(m,{preparation:{},persistence:temporary?'temporary':'persistent'});
      if(m.action==='start') {
        record.id=m.options.id;record.request.id=m.options.id;created=true; progress(m,'planning',0);progress(m,'analysis',1);
        if('${mode}'==='quota') return error(m,'VOTE_EFFECT_STORAGE_QUOTA','Injected storage quota');
        pending=m;return;
      }
      if(m.action==='cancel') { if(pending) {reply(pending,record);pending=null;} return reply(m,null); }
      if(m.action==='load') {
        if('${mode}'==='missing') return error(m,'VOTE_EFFECT_NOT_FOUND','Missing local analysis');
        record.id=m.id;record.request.id=m.id;created=true;return reply(m,record);
      }
      if(m.action==='storage') {temporary=m.persistence==='temporary';return reply(m,null);}
      if(m.action==='resume') { const id=record.id;record=structuredClone(fixture.full);record.id=id;record.request.id=id;created=true;return reply(m,record); }
      if(m.action==='dispose') {reply(m,null);self.close();return;}
      if(m.action==='evidence') return reply(m,{rows:[],committedThrough:5,nextAfter:null});
      if(m.action==='delete') {created=false;return reply(m,null);}
    };`;
  await context.route(/\/vote-effect\.worker(?:-[^/?]+)?\.(?:ts|js)(?:\?.*)?$/, r => r.fulfill({ contentType: 'text/javascript', body }));
  return f;
}
async function configureFake(page: Page, f: Awaited<ReturnType<typeof voteEffectPageFixture>>) {
  await importScenario(page, f.scenario);
  await page.getByLabel('Collegio Camera', { exact: true }).selectOption(locationKey(f.catalogue.destinations.find(d => d.location.chamber === 'camera' && d.location.code === '01')!.location));
  await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('5');
  await page.getByLabel('Scelta dell’incremento', { exact: true }).selectOption('manual');
  await page.getByLabel('Incremento manuale h', { exact: true }).selectOption('10');
}
test('mobile keyboard, field validation, cancellation, partial coverage and four useful events', async ({ context, page }, testInfo) => {
  await observe(context); const f = await fakeWorker(context, 'cancel'); await page.setViewportSize({ width: 360, height: 800 });
  await page.goto(route); await configureFake(page, f);
  await page.getByLabel('Rami dell’intervento', { exact: true }).selectOption('camera');
  await expect(page.getByLabel('Collegio Senato', { exact: true })).toHaveCount(0);
  await page.getByLabel('Rami dell’intervento', { exact: true }).selectOption('joint');
  await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('0');
  await page.getByRole('button', { name: 'Avvia analisi', exact: true }).click();
  await expect(page.locator('#ve-n-error')).toBeVisible(); expect(await calculations(page)).toEqual([]);
  await page.getByLabel('Numero di simulazioni dell’analisi', { exact: true }).fill('5');
  await page.getByRole('button', { name: 'Avvia analisi', exact: true }).click();
  await page.getByRole('button', { name: 'Annulla calcolo', exact: true }).click();
  await expect(page.getByRole('button', { name: 'Riprendi analisi', exact: true })).toBeEnabled();
  await expect(page.getByText(/1\/5 simulazioni confrontate/)).toBeVisible();
  const scroll = page.getByRole('region', { name: 'Tabella degli effetti, scorrimento orizzontale', exact: true });
  await scroll.focus(); await page.keyboard.press('ArrowRight'); await expect(scroll).toBeFocused();
  await expect.poll(() => scroll.evaluate(el => el.scrollLeft)).toBeGreaterThan(0);
  expect(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)).toBe(true);
  await page.getByRole('button', { name: 'Riprendi analisi', exact: true }).click();
  await expect(page.getByRole('table').first()).toContainText('4 aumenti osservati');
  await expect(page.getByText(/eventi insufficienti/i)).toHaveCount(0);
  await page.getByText('Valutazioni personali degli eletti', { exact: true }).click();
  await page.getByRole('combobox', { name: /^Valutazione / }).first().selectOption('2');
  expect(await calculations(page)).toEqual(['prepare', 'start', 'resume']);
  await page.screenshot({ path: testInfo.outputPath('mobile-page.png'), fullPage: true });
});
test('quota preserves the saved prefix and offers explicit temporary resume', async ({ context, page }) => {
  await observe(context); const f = await fakeWorker(context, 'quota'); await page.goto(route); await configureFake(page, f);
  await page.getByRole('button', { name: 'Avvia analisi', exact: true }).click();
  await expect(page.getByRole('region', { name: 'Avanzamento', exact: true }).getByText('Analisi non completata', { exact: true })).toBeVisible();
  await expect(page.getByText(/1\/5 simulazioni confrontate/)).toBeVisible();
  await page.getByRole('button', { name: 'Usa memoria temporanea', exact: true }).click();
  await expect(page.getByText(/Modalità temporanea: i nuovi dati/)).toBeVisible();
  await page.getByRole('button', { name: 'Riprendi analisi', exact: true }).click();
  await expect(page.getByText(/5\/5 simulazioni confrontate/)).toBeVisible();
});
test('a missing URL stays explicit and a scenario can start a new analysis without fallback', async ({ context, page }) => {
  await observe(context); await fakeWorker(context, 'missing'); await page.goto(`${route}?analysis=missing`);
  await expect(page.getByText('Analisi richiesta non disponibile in questo browser', { exact: true }).first()).toBeVisible();
  await expect(page.getByRole('heading', { name: /^Risultati ·/ })).toHaveCount(0); expect(await calculations(page)).toEqual([]);
  await page.getByRole('button', { name: 'Nuova analisi da scenario', exact: true }).click();
  expect(new URL(page.url()).searchParams.get('analysis')).toBeNull();
  await page.getByRole('button', { name: 'Usa lo scenario corrente', exact: true }).click();
  await expect(page.getByRole('region', { name: 'Scenario da analizzare', exact: true }).getByText('Apri l’editor per creare uno scenario oppure importa un file di scenario politico.', { exact: true })).toBeVisible();
});
test('editor and executed-result links hand off detached scenarios without replacing the draft', async ({ context, page }) => {
  const f = await commonPoliticsFixture(REFORM, 'M01'); f.scenario.execution.simulations = 1; f.scenario.execution.workers = { kind: 'fixed', count: 1 };
  await observe(context); await scenarioRoutes(context, f); await page.goto(`${base}/`);
  await page.evaluate(({ key, scenario }) => localStorage.setItem(key, JSON.stringify(scenario)), { key: politicsDraftKey, scenario: f.scenario });
  await page.goto(`${base}/politics/`);
  const current = page.getByRole('link', { name: 'Analizza l’effetto del voto su questo scenario', exact: true }); await expect(current).toBeVisible();
  await current.click(); await expect(page.getByRole('button', { name: 'Avvia analisi', exact: true })).toBeEnabled();
  expect(await calculations(page)).toEqual([]);
  await page.goto(`${base}/politics/`);
  await page.getByRole('button', { name: 'Avvia simulazione', exact: true }).click();
  const resultLink = page.getByRole('link', { name: 'Analizza l’effetto del voto dallo scenario eseguito', exact: true });
  await expect(resultLink).toBeVisible({ timeout: 60000 });
  await page.getByLabel('Nome scenario', { exact: true }).fill('Draft modificato dopo i risultati'); await page.getByLabel('Nome scenario', { exact: true }).blur();
  await resultLink.click(); await expect(page.getByRole('button', { name: 'Avvia analisi', exact: true })).toBeEnabled();
  await expect(page.getByRole('heading', { name: f.scenario.name, exact: true })).toBeVisible();
  expect(await page.evaluate(key => JSON.parse(localStorage.getItem(key)!).name, politicsDraftKey)).toBe('Draft modificato dopo i risultati');
  expect(await page.evaluate(key => JSON.parse(localStorage.getItem(key)!).scenario.name, voteEffectPageKey)).toBe(f.scenario.name);
});
