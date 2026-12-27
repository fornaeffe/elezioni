export type ElectionKind = 'politiche' | 'regionali-er' | 'comunali';

export interface PreparationProvenance {
  method: string;
  geographyVersion: string;
  authoredDefaultsSha256: string;
  sourceHashes: { id: string; sha256: string }[];
  notes: string[];
}
