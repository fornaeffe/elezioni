export type Cell = string | number | boolean | null;
export interface StoredTable { name: string; columns: string[]; rows: number; chunks: number; shared?: boolean; runIndexed?: boolean }
export interface ResultStorage {
  id: string;
  state: 'writing' | 'complete' | 'interrupted';
  tables: StoredTable[];
  completedSimulations: number;
  compressedBytes: number;
  maxChunkBytes: number;
  warningCounts: { info: number; warning: number; error: number };
}
