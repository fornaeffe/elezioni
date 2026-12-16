import { describe, expect, it } from 'vitest';
import { strToU8, zipSync } from 'fflate';
import { european2024Root, european2024VotesMember, visitEuropeanPreferenceRows } from './european-source';
import { prepareEuropeanPreferences } from './reform-preferences';
import { electionManifest, readCalibrationResults } from './poll-calibration-sources';
import { readReformManifest } from './reform-models';
import { fileURLToPath } from 'node:url';

const header = 'DATAELEZIONE;CIRCOSCRIZIONE;REGIONE;PROVINCIA;COMUNE;DESCRLISTA;COGNOME;NOME;DATANASCITA;LUOGONASCITA;SESSO;PREFERENZE';
const row = '09/06/2024;I : ITALIA NORD-OCCIDENTALE;PIEMONTE;TORINO;CHIESANUOVA;PARTITO DEMOCRATICO;TOIA;"PATRIZIA; FERMA";17/03/1950;POGLIANO MILANESE (MI);F;0';
const csv = (text: string) => strToU8(`\uFEFF${text}\r\n`);

function archive(change: (members: Record<string, Uint8Array>) => void = () => {}) {
  const votes = ['DESCREGIONE;DESCPROVINCIA;DESCCOMUNE;DESCLISTA;NUMVOTI'];
  const members: Record<string, Uint8Array> = {};
  for (let i = 1; i <= 5; i++) {
    const listColumn = i === 1 ? 'DESCRLISTA' : i === 2 ? 'DESCRLISTACONTR' : 'DESCRLISTACCP';
    votes.push(`R${i};P;M;L;10`);
    const rows = ['A;ONE;17/03/1950;X;F;0', 'B;TWO;17/03/1950;X;M;2'];
    members[`${european2024Root}Europee_Preferenze_Circ${i}_LivComune.csv`] = csv([
      header.replace('DESCRLISTA', listColumn),
      ...rows.map(person => `09/06/2024;${i};R${i};P;M;L;${person}`)
    ].join('\n'));
  }
  members[european2024VotesMember] = csv(votes.join('\n'));
  change(members);
  return zipSync(members);
}

describe('reviewed European 2024 CSV archive', () => {
  it('reads BOM, quotes and zero counts while preserving workbook birth identities', () => {
    const rows: unknown[] = [];
    visitEuropeanPreferenceRows(csv(`${header}\n${row}`), 1, r => rows.push(r));
    expect(rows).toEqual([{ region: 'PIEMONTE', province: 'TORINO', municipality: 'CHIESANUOVA',
      list: 'PARTITO DEMOCRATICO', surname: 'TOIA', name: 'PATRIZIA; FERMA', birthDateSerial: '18339', sex: 'F', marks: '0' }]);
  });
  it.each([
    ['DESCRLISTA', 'OTHER', 'schema'],
    ['17/03/1950', '31/02/1950', 'birth date'],
    ['17/03/1950', '18339', 'birth date'],
    ['09/06/2024', '08/06/2024', 'election date']
  ])('rejects source drift in %s', (before, after, error) => {
    expect(() => visitEuropeanPreferenceRows(csv(`${header}\n${row}`.replaceAll(before, after)), 1, () => {})).toThrow(error);
  });
  it('rejects empty tables and missing required identity fields', () => {
    expect(() => visitEuropeanPreferenceRows(csv(header), 1, () => {})).toThrow('Empty');
    expect(() => visitEuropeanPreferenceRows(csv(`${header}\n${row.replace(';TOIA;', ';;')}`), 1, () => {})).toThrow('Missing');
  });
  it('joins all five current tables to votes without dropping explicit zero preferences', () => {
    const result = prepareEuropeanPreferences(archive());
    expect(result.observations).toHaveLength(5);
    expect(result.audit).toEqual(Array.from({ length: 5 }, (_, i) => ({ constituency: i + 1, rows: 2, observations: 1, marks: 2 })));
    for (const observation of result.observations) {
      expect(observation.ballots).toBe(10);
      expect(observation.candidates.map(c => [c.gender, c.marks])).toEqual([['female', 0], ['male', 2]]);
    }
  });
  it('rejects missing tables, unmatched ballots, invalid counts and duplicate candidates', () => {
    const member = `${european2024Root}Europee_Preferenze_Circ1_LivComune.csv`;
    expect(() => prepareEuropeanPreferences(archive(m => { delete m[member]; }))).toThrow('Missing archive member');
    expect(() => prepareEuropeanPreferences(archive(m => { m[european2024VotesMember] = csv('DESCREGIONE;DESCPROVINCIA;DESCCOMUNE;DESCLISTA;NUMVOTI\nR1;P;M;OTHER;10'); }))).toThrow('Missing European ballot budget');
    expect(() => prepareEuropeanPreferences(archive(m => { m[member] = csv(new TextDecoder().decode(m[member]).replace(';M;2', ';M;-1')); }))).toThrow('Invalid historical integer');
    expect(() => prepareEuropeanPreferences(archive(m => { m[member] = csv(new TextDecoder().decode(m[member]).replace('B;TWO', 'A;ONE')); }))).toThrow('duplicate European roster');
  });
  it('keeps both acquisition manifests on the same reviewed archive and nested vote member', async () => {
    const root = fileURLToPath(new URL('../../../', import.meta.url));
    const reform = (await readReformManifest(root)).sources.find(s => s.id === 'european-2024')!;
    const history = (await electionManifest(root)).sources.find(s => s.id === 'europee-20240609')!;
    expect({ url: reform.url, bytes: reform.bytes, sha256: reform.sha256 }).toEqual({ url: history.url, bytes: history.bytes, sha256: history.sha256 });
    expect(history.member).toBe(european2024VotesMember);
    expect(history.additionalMembers).toEqual([`${european2024Root}EUROPEE_SCRUTINI&LISTE_FUORI_SEDE.csv`]);
    expect(reform.url).toBe('https://dait.interno.gov.it/documenti/opendata/europee/Europee-20240609.zip');
    const calibration = await readCalibrationResults(root);
    const result = calibration.results.find(r => r.sourceId === history.id)!;
    expect(result.sourceSha256).toBe(history.sha256);
    expect(result.members.map(m => m.name)).toEqual([history.member, ...history.additionalMembers!]);
  });
});
