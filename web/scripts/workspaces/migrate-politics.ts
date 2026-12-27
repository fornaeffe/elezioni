/** Offline conversion from the public common politics release. */
import { createWriteStream, openAsBlob } from 'node:fs';
import { link, mkdtemp, rm, rmdir } from 'node:fs/promises';
import { dirname, join, resolve } from 'node:path';
import { Writable } from 'node:stream';
import { parseArgs } from 'node:util';
import migration from '../../../data/migrations/politics-main-f6e634e.json' with { type: 'json' };
import { JsonStreamReader } from '../../src/lib/core/json-stream';
import { canonicalJson } from '../../src/lib/politics/scenario/dependencies';
import { authoredPoliticsDefault } from '../../src/lib/politics/scenario/defaults';
import { parsePoliticsScenario } from '../../src/lib/politics/scenario/validation';
import { POLITICS_SCENARIO_VERSION, type PoliticsScenario } from '../../src/lib/politics/scenario/schema';
import { byteHash } from '../../src/lib/politics/reform-2026/vote-share/source-codec';
import { pollChoiceId } from '../../src/lib/politics/reform-2026/vote-share/correspondences';
import type { SourcePoll } from '../../src/lib/politics/reform-2026/vote-share/source-types';
import { importPoliticsArchiveStream, parsePoliticsResult } from '../../src/lib/politics/files/results';
import { parsePoliticsCheckpoint, scenarioFingerprint } from '../../src/lib/politics/files/checkpoint';
import { record } from '../../src/lib/politics/files/validation';
import { diagnosticCells, diagnosticColumns, diagnosticEvent, diagnosticTableName, validateDiagnosticTable } from '../../src/lib/core/diagnostic-messages';
import type { ScrutinyWarning } from '../../src/lib/core/diagnostics';
import type { Cell } from '../../src/lib/core/result-storage-types';

type Row = PoliticsScenario['history']['sourceMemberships'][number];
type V1Poll = Omit<SourcePoll, 'normalized'> & {
  normalized: (SourcePoll['normalized'][number] & { members: string[] })[];
};
type V1Scenario = Omit<PoliticsScenario, 'schemaVersion' | 'history' | 'modelSettings'> & {
  schemaVersion: 1;
  history: Omit<PoliticsScenario['history'], 'polls' | 'sourceMemberships' | 'pooling'> & {
    sourceMemberships: (Omit<Row, 'm01Fractions'> & { provenance: string })[];
    pooling: (PoliticsScenario['history']['pooling'][number] & { provenance: string })[];
    polls: Omit<PoliticsScenario['history']['polls'], 'added'> & { added: V1Poll[] };
  };
  modelSettings: Omit<PoliticsScenario['modelSettings'], 'M01'> & {
    M01: PoliticsScenario['modelSettings']['M01'] & {
      compositions: (Omit<Row, 'members' | 'm01Fractions'> & { fractions: Record<string, number> })[];
    };
  };
};
const stripPoll = (poll: V1Poll): SourcePoll => ({
  ...poll, normalized: poll.normalized.map(({ members: _members, ...option }) => option),
});
const address = (row: Pick<Row, 'sourceId' | 'questionId' | 'choiceId'>) =>
  JSON.stringify([row.sourceId, row.questionId, row.choiceId]);

const encoder = new TextEncoder();

function convertScenario(value: unknown, draft: boolean): PoliticsScenario {
  const old = record(value) as V1Scenario;
  if (old.kind !== 'politics-scenario' || old.schemaVersion !== 1)
    throw new Error(`Serve uno scenario politico schema 1 della versione pubblica ${migration.mainCommit.slice(0, 7)}.`);
  if (canonicalJson(old.data.historical) !== canonicalJson(migration.sourceHistorical))
    throw new Error(`Fonte storica di origine non supportata. Atteso il riferimento della versione pubblica ${migration.mainCommit.slice(0, 7)}.`);
  const data = draft ? draftData(old.data) : old.data;
  const overrides = new Map(old.history.sourceMemberships.map(row => [address(row), row.members]));
  const { compositions, ...M01 } = old.modelSettings.M01;
  const fractions = new Map(compositions.map(row => [address(row), row.fractions]));
  const options = new Map<string, Row>();
  const append = (sourceId: string, choiceId: string, original: string[]) => {
    const row = { sourceId, questionId: 'ballot', choiceId };
    const key = address(row), members = overrides.get(key) ?? original;
    const m01Fractions = fractions.get(key) ??
      (members.length ? Object.fromEntries(members.map(id => [id, 1 / members.length])) : undefined);
    options.set(key, { ...row, members, ...(m01Fractions ? { m01Fractions } : {}) });
  };
  for (const option of migration.options) append(option.sourceId, option.choiceId, option.members);
  for (const poll of old.history.polls.added) for (const option of poll.normalized)
    if (!option.other) append(poll.id, pollChoiceId(poll.id, option.label), option.members);
  for (const key of [...overrides.keys(), ...fractions.keys()])
    if (!options.has(key)) throw new Error('Cannot convert an unknown or residual option: ' + key);

  const subjects = new Map(old.subjects.components.map(c => [c.id, c]));
  const newIds = new Set(old.newComponents.map(c => c.id));
  const labels = new Map<string, string>();
  for (const option of migration.options) if (option.label && option.members.length === 1 && !labels.has(option.members[0]))
    labels.set(option.members[0], option.label);
  for (const id of [
    ...migration.options.flatMap(option => option.members),
    ...[...options.values()].flatMap(row => [...row.members, ...Object.keys(row.m01Fractions ?? {})]),
    ...old.history.pooling.flatMap(row => [row.id, ...row.members]),
  ]) if (!subjects.has(id) && !newIds.has(id))
    subjects.set(id, { id, name: labels.get(id) ?? id, support: 'fitted' });
  return parsePoliticsScenario({ ...old, data, schemaVersion: POLITICS_SCENARIO_VERSION,
    subjects: { ...old.subjects, components: [...subjects.values()].sort((a, b) => a.id.localeCompare(b.id)) },
    history: { ...old.history, sourceMemberships: [...options.values()],
      pooling: old.history.pooling.map(({ id, members }) => ({ id, members })),
      polls: { ...old.history.polls, added: old.history.polls.added.map(stripPoll) } },
    modelSettings: { ...old.modelSettings, M01 },
  });
}

function draftData(data: PoliticsScenario['data']): PoliticsScenario['data'] {
  const { historical, catalogue } = authoredPoliticsDefault.data;
  if (canonicalJson(historical) !== canonicalJson(migration.targetHistorical))
    throw new Error('La fonte storica di destinazione non corrisponde a quella verificata per questa migrazione.');
  const updated = { ...data, historical, catalogue };
  if (canonicalJson(updated) !== canonicalJson(authoredPoliticsDefault.data))
    throw new Error('La bozza usa riferimenti geografici, legali o di modello diversi da quelli della release supportata.');
  return updated;
}

async function openJson(path: string) {
  const blob = await openAsBlob(path);
  const bytes = new Uint8Array(await blob.slice(0, 2).arrayBuffer());
  const gzip = bytes[0] === 0x1f && bytes[1] === 0x8b;
  return () => gzip ? blob.stream().pipeThrough(new DecompressionStream('gzip')) : blob.stream();
}

async function documentKind(reader: JsonStreamReader) {
  const found = Symbol('document kind');
  let kind: unknown;
  try {
    await reader.object(async key => {
      if (key !== 'kind') { await reader.skip(); return; }
      kind = await reader.value();
      throw found;
    });
  } catch (error) {
    if (error !== found) throw error;
  } finally { await reader.close(); }
  if (kind !== 'politics-scenario' && kind !== 'politics-result' && kind !== 'politics-result-archive')
    throw new Error('Serve una bozza, un risultato o un archivio nazionale della versione pubblica supportata.');
  return kind;
}

type Write = (text: string) => Promise<void>;

async function extractDraft(reader: JsonStreamReader, archive: boolean) {
  const found = Symbol('executed scenario');
  let scenario: unknown;
  const run = async (key: string) => {
    if (key !== 'executedScenario') { await reader.skip(); return; }
    scenario = await reader.value();
    throw found;
  };
  try {
    await reader.object(archive ? async key => {
      if (key === 'run') await reader.object(run);
      else await reader.skip();
    } : run);
  } catch (error) {
    if (error !== found) throw error;
    return convertScenario(scenario, true);
  }
  throw new Error('Il file non contiene lo scenario eseguito.');
}

const releasedDiagnosticTable = 'Diagnostic events v1';

function convertWarning(w: ScrutinyWarning): ScrutinyWarning {
  const code = w.code === 'R26_SEAT_TABLE_1' ? 'R26_SEAT_SOURCE'
    : /^R26_SEAT_TABLE_\d+$/.test(w.code) ? 'R26_POPULATION_NOTICE' : w.code;
  const scope = w.scope ?? (w.simulationId !== undefined ? 'simulation'
    : /^RESULT_/.test(w.code) || w.code === 'WORKER_ERROR' ? 'execution'
    : ['R26_CONDITIONAL_CANDIDATES', 'R26_PAIRED_MEAN_MODE', 'R26_FAST_SHARE_REFERENCE', 'R26_SEAT_SOURCE', 'R26_POPULATION_NOTICE'].includes(code)
      ? 'global' : undefined);
  const migrated = { ...w, code, ...(scope ? { scope } : {}) };
  if (code === 'I07_CROSS_REGION_RECOVERY') {
    const match = /^Provisional I07 ([^:]+): (\S+) -> (\S+); (retained|released|unresolved)\. Original entitlement preserved\.$/.exec(w.message);
    if (match) {
      const [, route, origin, destination, disposition] = match;
      migrated.details = { kind: code, route, origin, destination,
        outcome: disposition === 'retained' ? 'filled' : disposition === 'released' ? 'unfilled' : 'unresolved' };
    }
  } else if (code === 'R26_SEAT_SOURCE') {
    const censusDate = /^Dotazioni provvisorie I08 basate sul censimento del (\d{4}-\d{2}-\d{2});/.exec(w.message)?.[1];
    if (censusDate) migrated.details = { kind: code, method: 'census', censusDate };
    else if (w.message === 'Dotazioni tratte dal decreto di assegnazione indicato nella fonte.')
      migrated.details = { kind: code, method: 'decree' };
  }
  return migrated;
}

function convertedDiagnosticColumns(columns: string[]) {
  const withDetails = [...columns, 'Details'];
  validateDiagnosticTable(diagnosticTableName, withDetails);
  return withDetails;
}

function convertDiagnosticRow(cells: Cell[], columns: string[]) {
  if (cells.length + 1 !== columns.length) throw new Error('Riga del registro diagnostico di origine non valida.');
  return diagnosticCells(convertWarning(diagnosticEvent([...cells, null], columns)));
}

function convertCompactResult(document: Record<string, unknown>, executedScenario: PoliticsScenario) {
  const result = record(document.result) as unknown as ReturnType<typeof parsePoliticsResult>['result'];
  const tables = result.tables.map(table => {
    if (table.name !== releasedDiagnosticTable) return table;
    const columns = convertedDiagnosticColumns([...table.columns]);
    return { name: diagnosticTableName, columns: diagnosticColumns,
      rows: table.rows.map(row => convertDiagnosticRow([...row], columns)) };
  });
  return parsePoliticsResult({ ...document, executedScenario,
    result: { ...result, tables, warnings: result.warnings.map(convertWarning) } });
}

/** Result tables can exceed the size of one V8 string. Copy them one row at a time. */
async function writeArchive(reader: JsonStreamReader, write: Write) {
  let oldScenario: unknown, executedScenario: PoliticsScenario | undefined, checkpoint: unknown;
  const value = async () => write(JSON.stringify(await reader.value()));
  const object = async (field: (key: string) => Promise<void>) => {
    await write('{');
    let first = true;
    await reader.object(async key => {
      await write((first ? '' : ',') + JSON.stringify(key) + ':');
      first = false;
      await field(key);
    });
    await write('}');
  };
  const array = async (element: () => Promise<void>) => {
    await write('[');
    await reader.array(async index => {
      if (index) await write(',');
      await element();
    });
    await write(']');
  };
  const table = () => {
    let name: unknown, columns: string[] | undefined;
    return object(async key => {
      if (key === 'name') {
        name = await reader.value();
        await write(JSON.stringify(name === releasedDiagnosticTable ? diagnosticTableName : name));
      } else if (key === 'columns' && name === releasedDiagnosticTable) {
        columns = convertedDiagnosticColumns(await reader.value() as string[]);
        await write(JSON.stringify(diagnosticColumns));
      } else if (key === 'rows') {
        if (typeof name !== 'string' || name === releasedDiagnosticTable && !columns)
          throw new Error('Ordine dei campi della tabella diverso da quello esportato dalla release.');
        await array(async () => {
          const row = await reader.scalarArray();
          await write(JSON.stringify(columns ? convertDiagnosticRow(row, columns) : row));
        });
      } else await value();
    });
  };
  const result = () => object(key => key === 'tables' ? array(table)
    : key === 'warnings' ? array(async () => write(JSON.stringify(convertWarning(await reader.value() as ScrutinyWarning))))
    : value());
  const run = () => object(async key => {
    if (key === 'result') await result();
    else if (key === 'executedScenario') {
      oldScenario = await reader.value();
      executedScenario = convertScenario(oldScenario, false);
      await write(JSON.stringify(executedScenario));
    } else await value();
  });

  await write('{');
  let first = true;
  await reader.object(async key => {
    if (key === 'portableFit') { checkpoint = await reader.value(); return; }
    await write((first ? '' : ',') + JSON.stringify(key) + ':');
    first = false;
    if (key === 'run') await run();
    else await value();
  });
  if (!executedScenario || checkpoint === undefined) throw new Error('Archivio incompleto.');
  let portableFit = checkpoint === null ? null : parsePoliticsCheckpoint(checkpoint);
  if (portableFit !== null) {
    const oldFingerprint = await byteHash(encoder.encode(canonicalJson(oldScenario)));
    if (portableFit.scenarioSha256 !== oldFingerprint) throw new Error('Il checkpoint appartiene a un altro scenario.');
    portableFit = { ...portableFit, scenarioSha256: await scenarioFingerprint(executedScenario) };
  }
  await write(',"portableFit":' + JSON.stringify(portableFit) + '}\n');
}

async function writeStaged(path: string, gzip: boolean, convert: (write: Write) => Promise<void>) {
  const stream = new TransformStream<Uint8Array<ArrayBuffer>>();
  const output = gzip ? stream.readable.pipeThrough(new CompressionStream('gzip')) : stream.readable;
  const done = output.pipeTo(Writable.toWeb(createWriteStream(path, { flags: 'wx' })));
  void done.catch(() => undefined);
  const writer = stream.writable.getWriter();
  let buffer = '';
  try {
    await convert(async text => {
      buffer += text;
      if (buffer.length < 65536) return;
      await writer.write(encoder.encode(buffer));
      buffer = '';
    });
    if (buffer) await writer.write(encoder.encode(buffer));
    await writer.close();
    await done;
  } catch (error) {
    await writer.abort(error).catch(() => undefined);
    await done.catch(() => undefined);
    throw error;
  }
}

const { positionals, values } = parseArgs({ allowPositionals: true, options: { draft: { type: 'boolean' } } });
if (positionals.length !== 2) throw new Error('Uso: npm run migrate:politics -- [--draft] INPUT OUTPUT');
const [input, output] = positionals.map(path => resolve(path));
const read = await openJson(input);
const kind = await documentKind(new JsonStreamReader(read()));
const extract = values.draft && kind !== 'politics-scenario';
const staging = await mkdtemp(join(dirname(output), '.politics-migration-'));
const staged = join(staging, 'output');
try {
  await writeStaged(staged, output.toLowerCase().endsWith('.gz'), async write => {
    const reader = new JsonStreamReader(read());
    try {
      if (extract) {
        await write(JSON.stringify(await extractDraft(reader, kind === 'politics-result-archive')) + '\n');
        return;
      }
      if (kind === 'politics-result-archive') await writeArchive(reader, write);
      else {
        const document = record(await reader.value());
        const converted = kind === 'politics-scenario' ? convertScenario(document, true)
          : convertCompactResult(document, convertScenario(document.executedScenario, false));
        await write(JSON.stringify(converted) + '\n');
      }
      await reader.finish();
    } finally { await reader.close(); }
  });
  if (kind === 'politics-result-archive' && !extract) {
    // Validate the staged archive with the same streaming importer used by the app.
    const ignore = async () => {};
    const stagedRead = await openJson(staged);
    await importPoliticsArchiveStream(stagedRead(), { table: ignore, row: ignore, warning: ignore, commit: ignore, abort: ignore });
  }
  await link(staged, output);
  console.log(`Scritto ${output}`);
} finally {
  await rm(staged, { force: true });
  await rmdir(staging);
}
