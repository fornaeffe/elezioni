import { parse } from 'csv-parse/sync';
import { decode } from './formats';

/** Exact member paths in the reviewed December 2026 Ministry publication. */
export const european2024Root = 'Europee-20240609/';
export const european2024VotesMember = `${european2024Root}EUROPEE_SCRUTINI&LISTE_ITALIA_LivComune.csv`;

interface EuropeanPreferenceRow {
  region: string; province: string; municipality: string; list: string;
  surname: string; name: string; birthDateSerial: string; sex: string; marks: string;
}

function birthDateSerial(value: string): string {
  const parts = /^(\d{2})\/(\d{2})\/(\d{4})$/.exec(value);
  if (!parts) throw new Error(`Invalid European birth date ${value}`);
  const [, day, month, year] = parts.map(Number);
  const date = new Date(Date.UTC(year, month - 1, day));
  if (year < 1900 || year > 2024 || date.getUTCFullYear() !== year ||
      date.getUTCMonth() !== month - 1 || date.getUTCDate() !== day)
    throw new Error(`Invalid European birth date ${value}`);
  // Historical European person IDs used the workbook's raw Excel serial.
  // Keep that identity when the same recorded birthday is published as CSV.
  return String((date.getTime() - Date.UTC(1899, 11, 30)) / 86_400_000);
}

/** Consume records during parsing rather than retaining a million-row CSV table. */
export function visitEuropeanPreferenceRows(bytes: Uint8Array, constituency: number,
  visit: (row: EuropeanPreferenceRow) => void): void {
  if (!Number.isInteger(constituency) || constituency < 1 || constituency > 5)
    throw new Error(`Invalid European constituency ${constituency}`);
  const listColumn = constituency === 1 ? 'DESCRLISTA' : constituency === 2 ? 'DESCRLISTACONTR' : 'DESCRLISTACCP';
  const expected = ['DATAELEZIONE', 'CIRCOSCRIZIONE', 'REGIONE', 'PROVINCIA', 'COMUNE', listColumn,
    'COGNOME', 'NOME', 'DATANASCITA', 'LUOGONASCITA', 'SESSO', 'PREFERENZE'];
  let rows = 0;
  parse(decode(bytes).text, { delimiter: ';', bom: true, skip_empty_lines: true, trim: true,
    columns: (header: string[]) => {
      if (header.join('|') !== expected.join('|')) throw new Error('European preference CSV schema changed');
      return header;
    },
    on_record: (row: Record<string, string>) => {
      if (row.DATAELEZIONE !== '09/06/2024') throw new Error(`Invalid European election date ${row.DATAELEZIONE}`);
      for (const field of expected) if (!row[field]) throw new Error(`Missing European preference field ${field}`);
      visit({ region: row.REGIONE, province: row.PROVINCIA, municipality: row.COMUNE, list: row[listColumn],
        surname: row.COGNOME, name: row.NOME, birthDateSerial: birthDateSerial(row.DATANASCITA),
        sex: row.SESSO, marks: row.PREFERENZE });
      rows++;
      return null;
    }
  });
  if (!rows) throw new Error(`Empty European preference CSV ${constituency}`);
}
