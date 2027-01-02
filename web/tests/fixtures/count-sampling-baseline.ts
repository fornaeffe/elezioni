/** Test/benchmark reference from generation-math.ts at
 * 30581236d7923fdcc6890b0cfe321963bc3700a0 (before proposal 1).
 * Never import this historical sampler from runtime code. */
import { createNormalSampler, type Rng } from '../../src/lib/core/rng';

function gamma(shape: number, rng: Rng): number {
  if (shape < 1) return gamma(shape + 1, rng) * rng() ** (1 / shape);
  const normal = createNormalSampler(rng), d = shape - 1 / 3, c = 1 / Math.sqrt(9 * d);
  for (;;) {
    const x = normal(0, 1), t = 1 + c * x;
    if (t <= 0) continue;
    const v = t ** 3, u = rng();
    if (u < 1 - 0.0331 * x ** 4 || Math.log(u) < x * x / 2 + d * (1 - v + Math.log(v))) return d * v;
  }
}
export function baselineBinomial(n: number, p: number, rng: Rng): number {
  if (!Number.isSafeInteger(n) || n < 0 || !Number.isFinite(p) || p < 0 || p > 1) throw new RangeError('Invalid binomial parameters');
  if (p === 0 || n === 0) return 0;
  if (p === 1) return n;
  if (p > 0.5) return n - baselineBinomial(n, 1 - p, rng);
  if (n <= 32) { let k = 0; for (let i = 0; i < n; i++) k += Number(rng() < p); return k; }
  if (n * p < 20) {
    let position = -1, k = 0;
    for (;;) { position += 1 + Math.floor(Math.log(1 - rng()) / Math.log1p(-p)); if (position >= n) return k; k++; }
  }
  const a = 1 + Math.floor(n / 2), b = n + 1 - a, ga = gamma(a, rng), gb = gamma(b, rng), x = ga / (ga + gb);
  return x >= p ? baselineBinomial(a - 1, p / x, rng) : a + baselineBinomial(b - 1, (p - x) / (1 - x), rng);
}
export function baselineMultinomial(n: number, probabilities: readonly number[], rng: Rng): number[] {
  const massTotal = probabilities.reduce((a, b) => a + b, 0);
  if (!probabilities.length || probabilities.some(p => !Number.isFinite(p) || p < 0) || !(massTotal > 0)) throw new RangeError('Invalid category probabilities');
  let remaining = n, mass = massTotal;
  return probabilities.map((p, i) => {
    const k = !remaining || !p ? 0 : i === probabilities.length - 1 || mass <= p ? remaining : baselineBinomial(remaining, Math.max(0, Math.min(1, p / mass)), rng);
    remaining -= k; mass -= p;
    return k;
  });
}
