export const acceptancePolicy = 'focused-browser-v4';
export type AcceptanceProfile = 'development' | 'release' | 'extended';
export function acceptanceProfile(value = 'release'): AcceptanceProfile {
  if (value !== 'development' && value !== 'release' && value !== 'extended') throw new Error(`Unknown acceptance profile: ${value}`);
  return value;
}

export interface ArtifactReceipt { path: string; bytes: number; sha256: string }
export function requireIdenticalArtifacts(cold: ArtifactReceipt[], warm: ArtifactReceipt[]) {
  const canonical = (rows: ArtifactReceipt[]) => {
    if (!rows.length || new Set(rows.map(r => r.path)).size !== rows.length) throw new Error('Missing or duplicate artifact receipts');
    return JSON.stringify([...rows].sort((a, b) => a.path.localeCompare(b.path))
      .map(({ path, bytes, sha256 }) => ({ path, bytes, sha256 })));
  };
  if (canonical(cold) !== canonical(warm)) throw new Error('Cold/warm preparation artifacts differ');
  return { compared: cold.length, identical: true };
}
