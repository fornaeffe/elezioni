export interface ResultTable {
  name: string;
  columns: string[];
  rows: Array<Record<string, string | number | boolean | null>>;
}
