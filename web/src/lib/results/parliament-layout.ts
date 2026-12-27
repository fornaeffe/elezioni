export interface ParliamentGroup {
  id: string;
  name: string;
  color: string;
  value: number | null;
  minimum: boolean;
}

/** Largest remainders preserve the rounded total; ties follow input order. */
function roundedCounts(values: readonly number[], total = Math.round(values.reduce((sum, n) => sum + n, 0))): number[] {
  const counts = values.map(Math.floor);
  const order = values.map((value, i) => ({ i, remainder: value - counts[i] }))
    .sort((a, b) => b.remainder - a.remainder || a.i - b.i);
  for (let i = 0, remaining = total - counts.reduce((sum, n) => sum + n, 0); i < remaining; i++) counts[order[i].i]++;
  return counts;
}

/** Concentric semicircles with comparable radial and tangential spacing.
 * Angular ordering keeps each political group in one contiguous sector. */
export function parliamentLayout(values: readonly number[]) {
  const counts = roundedCounts(values), total = counts.reduce((sum, n) => sum + n, 0);
  const innerRadius = 110, outerRadius = 250;
  const interior = { x: 260, y: 260, radius: innerRadius };
  if (!total) return { dots: [], radius: 0, interior };
  const depth = outerRadius - innerRadius;
  const meanArcLength = Math.PI * (innerRadius + outerRadius) / 2;
  // Balance depth / rows against meanArcLength / (total / rows).
  // This uses the annulus evenly instead of leaving wide gaps between rows
  // while tangential spacing limits the size of the dots.
  const rows = Math.max(1, Math.round(Math.sqrt(total * depth / meanArcLength)));
  const spacing = depth / rows;
  const radii = Array.from({ length: rows }, (_, i) => innerRadius + (i + 0.5) * spacing);
  const circumference = radii.reduce((sum, r) => sum + r, 0);
  const rowCounts = roundedCounts(radii.map(r => total * r / circumference), total);
  const positions = radii.flatMap((r, row) => Array.from({ length: rowCounts[row] }, (_, i) => {
    const angle = Math.PI * (1 - (i + 0.5) / rowCounts[row]);
    return { x: interior.x + r * Math.cos(angle), y: interior.y - r * Math.sin(angle), angle, row };
  })).sort((a, b) => b.angle - a.angle || a.row - b.row);
  let at = 0;
  const dots = counts.flatMap((count, group) => positions.slice(at, at += count).map(p => ({ x: p.x, y: p.y, group })));
  const tangentialSpacing = Math.min(...radii.map((r, i) => Math.PI * r / Math.max(1, rowCounts[i])));
  return { dots, radius: Math.min(spacing, tangentialSpacing) * 0.38, interior };
}
