import { expect, it } from 'vitest';
import { generationFixture } from './generation.fixture';
import { completeScrutinyFixture } from './scrutiny.fixture';
import { runPoliticsReformScrutiny } from './scrutiny';
import { createReformPresentation, buildReformSeatChart } from './result-presentation';
import { createSimulationResultExport, parseSimulationResultExport } from '../../core/result-export';
import { diagnosticTableName, createMessageSummary } from '../../core/diagnostic-messages';
import { createDefaultCommonPoliticsScenario } from '../scenario/defaults';

it('emits I12 once as context information across drains and separate compute tasks', () => {
  const { scenario, snapshot } = generationFixture();
  const territory = snapshot.seats.chambers.find(c => c.chamber === 'camera')!.territories.find(t => t.kind === 'ordinary')!;
  const colleges = new Set(snapshot.seats.chambers.find(c => c.chamber === 'camera')!.colleges.filter(c => c.territoryId === territory.id).map(c => c.id));
  const listId = scenario.lists.camera.find(l => l.kind !== 'other')!.id;
  for (const row of scenario.coverage) if (row.chamber === 'camera' && colleges.has(row.collegeId)) row.listIds = row.listIds.filter(id => id !== listId);
  const presentation = createReformPresentation(scenario, snapshot, 2);
  const input = completeScrutinyFixture(60), legal = runPoliticsReformScrutiny(input);
  const trace = { warnings: [], references: [], normalization: [], streamVersion: 'test', snapshotVersion: snapshot.version, modelVersion: snapshot.models.version };
  const oldWarning = { code: 'I12_TERRITORIAL_ELIGIBILITY', severity: 'warning' as const, electionKind: 'politiche' as const, simulationId: 1, message: 'Old event' };
  presentation.add(input, { ...legal, warnings: [...legal.warnings, oldWarning] }, trace);
  const first = presentation.drain();
  const notices = first.warnings.filter(w => w.code === 'I12_TERRITORIAL_ELIGIBILITY');
  expect(notices).toHaveLength(1);
  expect(notices[0]).toMatchObject({ scope: 'global', severity: 'info', occurrences: 1 });
  expect(notices[0].simulationId).toBeUndefined();
  expect(first.tables.find(t => t.name === diagnosticTableName)!.rows.filter(r => r.Code === oldWarning.code)).toEqual([
    expect.objectContaining({ Scope: 'global', Severity: 'info', Simulation: null, Occurrences: 1 }),
  ]);
  const summary = createMessageSummary(2, 2);
  notices.forEach(w => summary.add(w));
  expect(summary.finish().groupCount).toBe(0);
  presentation.add({ ...input, simulationId: 2 }, legal, trace);
  expect(presentation.drain().warnings.some(w => w.code === oldWarning.code)).toBe(false);
  expect(createReformPresentation(scenario, snapshot, 1, { includeContext: false }).finish().warnings.some(w => w.code === oldWarning.code)).toBe(false);
  scenario.renewal = 'senato';
  const senateOnly = createReformPresentation(scenario, snapshot, 1).finish();
  expect(senateOnly.warnings.some(w => w.code === oldWarning.code)).toBe(false);
});

it('single-run charts resolve immutable common subject names and exclude other runs/chambers', () => {
  const scenario = createDefaultCommonPoliticsScenario();
  const list = scenario.subjects.lists.find(l => l.coalitionId)!;
  const coalition = scenario.subjects.coalitions.find(c => c.id === list.coalitionId)!;
  const rows = [
    { Simulation: 2, Chamber: 'camera', Category: 'ordinary', List: list.id, Subject: `coalition:${coalition.id}`, Status: 'filled' },
    { Simulation: 2, Chamber: 'camera', Category: 'bonus', List: list.id, Subject: `coalition:${coalition.id}`, Status: 'unfilled' },
    { Simulation: 1, Chamber: 'camera', Category: 'ordinary', List: list.id, Subject: '', Status: 'filled' },
    { Simulation: 2, Chamber: 'senato', Category: 'ordinary', List: list.id, Subject: '', Status: 'filled' }
  ];
  const bars = buildReformSeatChart({ name: 'Saved seats', columns: Object.keys(rows[0]), rows }, 'camera', 2, scenario);
  expect(bars.map(b => [b.label, b.seats, b.color])).toEqual([
    [`Ordinari / ${list.name} / coperti`, 1, list.color], [`Premio / Coalizione: ${coalition.name} / non coperti`, 1, coalition.color]
  ]);
});

it('retains different message contexts, deduplicates only identical events, and scopes global conditions explicitly', () => {
  const { scenario, snapshot } = generationFixture(), input = completeScrutinyFixture(60);
  const legal = runPoliticsReformScrutiny(input), presentation = createReformPresentation(scenario, snapshot, 1);
  const warning = { code: 'SAME', simulationId: input.simulationId, electionKind: 'politiche' as const, severity: 'warning' as const, message: 'Original wording', chamber: 'camera' as const, seatId: 'A' };
  presentation.add(input, { ...legal, warnings: [warning, warning, { ...warning, chamber: 'senato' }, { ...warning, seatId: 'B' }] }, { warnings: [], references: [], normalization: [], streamVersion: 'test', snapshotVersion: snapshot.version, modelVersion: snapshot.models.version });
  const batch = presentation.drain();
  expect(batch.warnings.filter(w => w.code === 'SAME').map(w => [w.message, w.chamber, w.seatId, w.occurrences])).toEqual([
    ['Original wording', 'camera', 'A', 2], ['Original wording', 'senato', 'A', 1], ['Original wording', 'camera', 'B', 1]
  ]);
  expect(batch.warnings.find(w => w.code === 'R26_CONDITIONAL_CANDIDATES')?.scope).toBe('global');
  const rows = batch.tables.find(t => t.name === diagnosticTableName)!.rows.filter(r => r.Code === 'SAME');
  expect(rows).toHaveLength(3); expect(rows[0]).toMatchObject({ Simulation: input.simulationId, Scope: 'simulation', Occurrences: 2, Seat: 'A' });
});

it('keeps failed/partial runs in the requested denominator and exports distinct legal and conditional outcomes', () => {
  const { scenario, snapshot } = generationFixture(), input = completeScrutinyFixture(60);
  input.simulationId = 3;
  const legal = runPoliticsReformScrutiny(input);
  const presentation = createReformPresentation(scenario, snapshot, 3);
  const trace = { warnings: [], references: [], normalization: [], streamVersion: 'test-v1', snapshotVersion: snapshot.version, modelVersion: snapshot.models.version };
  presentation.add(input, legal, trace);
  presentation.add({ ...input, simulationId: 4 }, { ...legal, simulationId: 4, status: 'non-computable', bonus: { ...legal.bonus, status: 'non-computable', awards: [], blockers: [{ chamber: 'camera', reason: 'missing-chamber-data' }] },
    stages: [{ norm: 'N18', chamber: 'camera', status: 'non-computable', reason: 'cap-group-capacity-mismatch', affectedIds: ['test'] }] }, trace);
  presentation.failure(5, new Error('No legal progress'));
  const output = presentation.finish(), find = (name: string) => output.tables.find(t => t.name === name)!;
  expect(find('Reform overview').rows[0]).toMatchObject({ Requested: 3, Complete: 1, 'Non-computable': 2 });
  expect(find('Reform overview').rows[0]['Joint bonus probability / requested']).toBe(1 / 3);
  expect(find('Reform runs').rows.map(r => r.Simulation)).toEqual([3, 4, 5]);
  expect(output.warnings).toContainEqual(expect.objectContaining({ code: 'R26_N18_NON_COMPUTABLE', severity: 'error', message: expect.stringContaining('cap-group-capacity-mismatch') }));
  expect(find('Vote-based entitlements').rows).toHaveLength(4);
  expect(find('Candidate outcomes (conditional)').rows.length).toBeGreaterThan(0);
  expect(find('Models, references and conditions').rows).toContainEqual(expect.objectContaining({ Kind: 'Candidate/vote condition', Value: expect.stringContaining('unknown-ballot-composition') }));
  expect(find('I11 zero-entitlement exclusions').rows.length).toBeGreaterThan(0);
  expect(find('Models, references and conditions').rows).toContainEqual(expect.objectContaining({ Kind: 'Applied interpretation', Value: expect.stringContaining('I11-v1') }));
  const bars = buildReformSeatChart(find('Seat entitlement and election locations'), 'camera', 3);
  expect(bars.reduce((n, b) => n + b.seats, 0)).toBe(392);
  expect(bars.some(b => b.label.startsWith('Premio /'))).toBe(true);
  const result = { type: 'result' as const, status: 'completed' as const, ...output,
    benchmark: { startedAt: '2026-10-20T00:00:00Z', elapsedMs: 10, simulations: 3, dataVersion: scenario.snapshotVersion, scrutinyAlgorithmId: scenario.algorithmId, seed: scenario.seed } };
  expect(()=>createSimulationResultExport({scenario,result,exportedAt:'2026-10-20T00:00:00Z'})).toThrow('Only latest');
});

it('reports census seat sources once while keeping per-chamber scrutiny provenance', () => {
  const { scenario, snapshot } = generationFixture();
  const input = completeScrutinyFixture(60);
  if (input.renewal.kind !== 'joint') throw new Error('Expected joint renewal fixture');
  for (const chamber of [input.renewal.camera, input.renewal.senato]) {
    chamber.seatTable = {
      kind: 'provisional-census', method: 'I08-v1', version: 'test',
      censusDate: snapshot.seats.geography.censusDate, geographyVersion: input.geographyVersion,
      reference: 'test census',
    };
  }
  const legal = runPoliticsReformScrutiny(input);
  expect(legal.interpretations).toContainEqual({ id: 'I08', version: 'I08-v1' });
  expect(legal.seatTables).toEqual([
    { chamber: 'camera', source: input.renewal.camera.seatTable },
    { chamber: 'senato', source: input.renewal.senato.seatTable },
  ]);
  expect(legal.warnings.filter(w => w.code === 'I08_PROVISIONAL_SEATS').map(w => w.chamber)).toEqual(['camera', 'senato']);

  const presentation = createReformPresentation(scenario, snapshot, 1);
  presentation.add(input, legal, { warnings: [], references: [], normalization: [], streamVersion: 'test',
    snapshotVersion: snapshot.version, modelVersion: snapshot.models.version });
  const seatMessages = presentation.drain().warnings.filter(w => ['R26_SEAT_SOURCE', 'I08_PROVISIONAL_SEATS'].includes(w.code));
  expect(seatMessages).toEqual([expect.objectContaining({ code: 'R26_SEAT_SOURCE', severity: 'info', scope: 'global',
    details: { kind: 'R26_SEAT_SOURCE', method: 'census', censusDate: snapshot.seats.geography.censusDate } })]);
});

it('preserves vote-based entitlements when preference-dependent candidate identities cannot be filled', () => {
  const { scenario, snapshot } = generationFixture(), input = completeScrutinyFixture(60);
  const supplied = runPoliticsReformScrutiny(input);
  if (input.renewal.kind !== 'joint') throw new Error();
  for (const c of [input.renewal.camera, input.renewal.senato]) for (const slate of c.ordinarySlates) slate.preferences = { kind: 'missing', reason: 'No supplied candidate preference data' };
  const missing = runPoliticsReformScrutiny(input);
  expect(missing.status).toBe('partial');
  expect(missing.chambers[0].national).toEqual(supplied.chambers[0].national);
  const presentation = createReformPresentation(scenario, snapshot, 1);
  presentation.add(input, missing, { warnings: [], references: [], normalization: [], streamVersion: 'test', snapshotVersion: snapshot.version, modelVersion: snapshot.models.version });
  const result = presentation.finish();
  const ledger = result.tables.find(t => t.name === 'Seat entitlement and election locations')!;
  expect(ledger.rows).toHaveLength(588);
  expect(ledger.rows.some(r => r.Status !== 'filled' && r.Candidate === null)).toBe(true);
  expect(result.tables.find(t => t.name === 'Models, references and conditions')!.rows).toContainEqual(expect.objectContaining({ Kind: 'Candidate/vote condition', Value: expect.stringContaining('missing-preferences') }));
  expect(result.tables.find(t => t.name === 'Reform overview')!.rows[0]).toMatchObject({ Requested: 1, Partial: 1 });
});

it('releases drained detail while keeping detached batches and cumulative requested-run summaries', () => {
  const { scenario, snapshot } = generationFixture(), input = completeScrutinyFixture(60);
  const legal = runPoliticsReformScrutiny(input);
  const presentation = createReformPresentation(scenario, snapshot, 3);
  presentation.add(input, legal, { warnings: [], references: [], normalization: [], streamVersion: 'test', snapshotVersion: snapshot.version, modelVersion: snapshot.models.version });
  const first = presentation.drain();
  const firstLedger = first.tables.find(t => t.name === 'Seat entitlement and election locations')!;
  expect(firstLedger.rows).toHaveLength(588);
  expect(presentation.drain().tables.every(t => t.rows.length === 0)).toBe(true);
  presentation.failure(2, new Error('No legal progress'));
  const failed = presentation.drain();
  expect(failed.tables.find(t => t.name === 'Reform runs')!.rows).toEqual([
    { Simulation: 2, Status: 'non-computable', Bonus: 'unknown', Reason: 'No legal progress' }
  ]);
  expect(failed.warnings).toContainEqual(expect.objectContaining({ code: 'R26_RUN_ERROR', simulationId: 2 }));
  const final = presentation.finish();
  expect(firstLedger.rows).toHaveLength(588);
  expect(final.tables.find(t => t.name === 'Seat entitlement and election locations')!.rows).toEqual([]);
  expect(final.tables.find(t => t.name === 'Reform overview')!.rows[0]).toMatchObject({
    Requested: 3, Complete: 1, 'Non-computable': 1, 'Joint bonus probability / requested': 1 / 3
  });
});
