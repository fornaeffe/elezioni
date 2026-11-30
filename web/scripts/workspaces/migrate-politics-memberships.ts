/** Offline conversion of common politics v1 files. Never imported by the app. */
import { readFile, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { gzipSync, gunzipSync } from 'node:zlib';
import { fileURLToPath } from 'node:url';
import { parseArgs } from 'node:util';
import { canonicalJson, verifyAssetBytes } from '../../src/lib/politics/scenario/dependencies';
import { parsePoliticsScenario } from '../../src/lib/politics/scenario/validation';
import { POLITICS_SCENARIO_VERSION, type Asset, type PoliticsScenario } from '../../src/lib/politics/scenario/schema';
import { byteHash, validateSourceEnvelope } from '../../src/lib/politics/reform-2026/vote-share/source-codec';
import { pollChoiceId } from '../../src/lib/politics/reform-2026/vote-share/correspondences';
import type { CompactSource, SourcePoll } from '../../src/lib/politics/reform-2026/vote-share/source-types';
import { parsePoliticsArchive, parsePoliticsResult } from '../../src/lib/politics/files/results';
import { scenarioFingerprint } from '../../src/lib/politics/files/checkpoint';

type Row = PoliticsScenario['history']['sourceMemberships'][number];
type V1Poll = Omit<SourcePoll, 'normalized'> & {
  normalized: (SourcePoll['normalized'][number] & { members: string[] })[];
};
type V1Choice = { id: string; eventId: string; label: string; members: string[]; method: string };
type V1Catalogue = { schemaVersion: 1; id: string; payload: Omit<CompactSource['payload'], 'choices' | 'polls'> & {
  correspondencePolicy: unknown; citations: unknown;
  choices: V1Choice[]; polls: V1Poll[];
} };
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

function convertScenario(old: V1Scenario, catalog: V1Catalogue, data: PoliticsScenario['data']) {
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
  for (const choice of catalog.payload.choices) append(choice.eventId, choice.id, choice.members);
  const polls = [...catalog.payload.polls, ...old.history.polls.added];
  for (const poll of polls) for (const option of poll.normalized)
    if (!option.other) append(poll.id, pollChoiceId(poll.id, option.label), option.members);
  for (const key of [...overrides.keys(), ...fractions.keys()])
    if (!options.has(key)) throw new Error('Cannot convert an unknown or residual option: ' + key);

  const subjects = new Map(old.subjects.components.map(c => [c.id, c]));
  const newIds = new Set(old.newComponents.map(c => c.id));
  const labels = new Map<string, string>();
  for (const choice of catalog.payload.choices) if (choice.members.length === 1 && !labels.has(choice.members[0]))
    labels.set(choice.members[0], choice.label);
  for (const id of [
    ...catalog.payload.choices.flatMap(c => c.members),
    ...polls.flatMap(p => p.normalized.flatMap(a => a.members)),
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

const { positionals, values } = parseArgs({ allowPositionals: true, options: {
  'target-scenario': { type: 'string' }, 'asset-root': { type: 'string' },
} });
if (positionals.length !== 3)
  throw new Error('Usage: migrate-politics-memberships INPUT V1_HISTORICAL.json OUTPUT [--target-scenario V2.json] [--asset-root DIR]');
const [input, catalogPath, output] = positionals;
const bytes = await readFile(input);
const document = JSON.parse((bytes[0] === 0x1f && bytes[1] === 0x8b ? gunzipSync(bytes) : bytes).toString('utf8'));
const old = (document.kind === 'politics-result-archive' ? document.run.executedScenario :
  document.kind === 'politics-result' ? document.executedScenario : document) as V1Scenario;
if (old.kind !== 'politics-scenario' || old.schemaVersion !== 1) throw new Error('Expected an exported common politics v1 draft, result or archive.');
const catalogBytes = new Uint8Array(await readFile(catalogPath));
await verifyAssetBytes(old.data.historical, catalogBytes);
const catalog: V1Catalogue = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(catalogBytes));
if (catalog.schemaVersion !== 1 || catalog.id !== old.data.historical.version) throw new Error('Expected the exact historical v1 catalog.');

let converted: unknown;
if (document.kind === 'politics-scenario') {
  const target = JSON.parse(await readFile(values['target-scenario'] ?? new URL('../../../data/politics-default-scenario.json', import.meta.url), 'utf8'));
  const { historical, catalogue } = target.data as { historical: Asset; catalogue: Asset };
  if (historical.schemaVersion !== 2 || catalogue.schemaVersion !== 2) throw new Error('Expected v2 target pins.');
  const assetRoot = values['asset-root'] ?? fileURLToPath(new URL('../../static/', import.meta.url));
  const read = async (pin: Asset) => {
    const asset = new Uint8Array(await readFile(resolve(assetRoot, pin.uri.replace(/^\/+/, ''))));
    await verifyAssetBytes(pin, asset);
    return JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(asset));
  };
  const next: CompactSource = await read(historical);
  await validateSourceEnvelope(next);
  await read(catalogue);
  const { choices, polls, correspondencePolicy: _policy, citations: _citations, ...observations } = catalog.payload;
  const expected = { ...observations,
    choices: choices.map(c => ({ id: c.id, eventId: c.eventId, label: c.label, specialBallot: c.method === 'opaque-special-ballot' })),
    polls: polls.map(stripPoll) };
  if (canonicalJson(next.payload) !== canonicalJson(expected)) throw new Error('The v2 catalog must represent the same observations as the v1 pin.');
  converted = convertScenario(old, catalog, { ...old.data, historical, catalogue });
} else {
  // The archived execution retains its original dependency identities and fitted bytes.
  const executedScenario = convertScenario(old, catalog, old.data);
  if (document.kind === 'politics-result-archive') {
    let portableFit = document.portableFit;
    if (portableFit !== null) {
      const oldFingerprint = await byteHash(new TextEncoder().encode(canonicalJson(old)));
      if (portableFit.scenarioSha256 !== oldFingerprint) throw new Error('The v1 checkpoint belongs to a different scenario.');
      portableFit = { ...portableFit, scenarioSha256: await scenarioFingerprint(executedScenario) };
    }
    converted = await parsePoliticsArchive({ ...document, portableFit, run: { ...document.run, executedScenario } });
  } else if (document.kind === 'politics-result') converted = parsePoliticsResult({ ...document, executedScenario });
  else throw new Error('Unexpected politics file kind: ' + document.kind);
}
const json = JSON.stringify(converted) + '\n';
await writeFile(output, output.endsWith('.gz') ? gzipSync(json) : json, { flag: 'wx' });
