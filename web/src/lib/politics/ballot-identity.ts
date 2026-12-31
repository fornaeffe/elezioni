/** Full legal addresses, including a candidate's local candidature. A person
 * can appear elsewhere too; equal uni/pluri codes in another scope are not it. */
export function legacyUniCandidateKey(row: {
  CIRCOSCRIZIONE: unknown; COLLEGIOPLURINOMINALE: unknown; COLLEGIOUNINOMINALE: unknown; CANDIDATO: string | null;
}): string {
  return JSON.stringify([String(row.CIRCOSCRIZIONE), String(row.COLLEGIOPLURINOMINALE), String(row.COLLEGIOUNINOMINALE), row.CANDIDATO]);
}

export function legacyPluriCandidateKey(row: {
  CIRCOSCRIZIONE: unknown; COLLEGIOPLURINOMINALE: unknown; LISTA: string; NUMERO: number; CANDIDATO: string;
}): string {
  return JSON.stringify([String(row.CIRCOSCRIZIONE), String(row.COLLEGIOPLURINOMINALE), row.LISTA, row.NUMERO, row.CANDIDATO]);
}
