import { createNormalSampler, createSeededRng, type Rng } from '../../core/rng';

export const GENERATION_STREAM_VERSION = 'r26-generation-streams-v1';
/** Count algorithm identity, separate from the probability law and legal RNG. */
export const COUNT_SAMPLER_VERSION = 'binomial-geometric-inversion-btpe-v1';
/** Entity-addressed streams are invariant to iteration order, chunk size and
 * consumption in a different model or chamber. Legal draws use another namespace. */
export function generationRng(seed: string, simulationId: number, ...scope: (string | number)[]): Rng {
  return createSeededRng(JSON.stringify([GENERATION_STREAM_VERSION, seed, simulationId, ...scope]));
}
export function generationNormal(seed: string, simulationId: number, ...scope: (string | number)[]): number {
  return createNormalSampler(generationRng(seed, simulationId, ...scope))(0, 1);
}
export const sum = (xs: readonly number[]): number => xs.reduce((a, b) => a + b, 0);
export const mean = (xs: readonly number[]): number => xs.length ? sum(xs) / xs.length : 0;
export const variance = (xs: readonly number[]): number => mean(xs.map(x => (x - mean(xs)) ** 2));
export const logit = (p: number): number => Math.log(Math.max(1e-9, Math.min(1 - 1e-9, p)) / Math.max(1e-9, 1 - Math.min(1 - 1e-9, p)));
export const logistic = (x: number): number => 1 / (1 + Math.exp(-x));

/** Integer reconstruction for statistical preparation, never legal scrutiny.
 * Exact integer weights use BigInt, with canonical seeded ties. */
export function apportion(total: number, weights: readonly number[], rng?: Rng): number[] {
  if (!Number.isSafeInteger(total) || total < 0 || weights.some(w => !Number.isSafeInteger(w) || w < 0)) throw new RangeError('Invalid integer reconstruction');
  const denominator = weights.reduce((s, w) => s + BigInt(w), 0n);
  if (denominator === 0n) {
    if (total) throw new RangeError('Positive total has no reconstruction support');
    return weights.map(() => 0);
  }
  // Without a stream, break ties in input order (central deterministic previews).
  const rows = weights.map((w, i) => ({ i, n: BigInt(total) * BigInt(w), tie: rng ? rng() : i }));
  const result = rows.map(r => Number(r.n / denominator));
  const rank = rows.sort((a, b) => {
    const ra = a.n % denominator, rb = b.n % denominator;
    return ra === rb ? a.tie - b.tie : ra > rb ? -1 : 1;
  });
  const remaining = total - sum(result);
  for (let i = 0; i < remaining; i++) result[rank[i].i]++;
  return result;
}

// log Gamma(x) - ((x - 1/2) log(x) - x + log(2 pi)/2), for integer x.
// Small arguments use factorials; the asymptotic series is used only at x >= 32.
const smallStirling = Array.from({ length: 32 }, (_, x) => {
  if (!x) return 0;
  let logFactorial = 0;
  for (let i = 2; i < x; i++) logFactorial += Math.log(i);
  return logFactorial - (x - 0.5) * Math.log(x) + x - Math.log(2 * Math.PI) / 2;
});
function stirlingCorrection(x: number): number {
  if (x < smallStirling.length) return smallStirling[x];
  const square = x * x;
  return (1 / 12 - (1 / 360 - (1 / 1260 - (1 / 1680 - 1 / (1188 * square)) / square) / square) / square) / x;
}

/** BTPE: triangle/parallelogram/exponential proposal around the binomial mode.
 * Kachitvichyanukul & Schmeiser (1988), also used by NumPy (distributions.c).
 * Acceptance uses the binomial PMF ratio, never a normal/Poisson approximation.
 * log1p and Stirling remainders avoid subtracting two large log-factorials.
 * No parameter cache: multinomial conditional n and p change at every category. */
function binomialBtpe(n: number, p: number, rng: Rng): number {
  const q = 1 - p, centre = (n + 1) * p, mode = Math.floor(centre), midpoint = mode + 0.5;
  const halfWidth = Math.floor(2.195 * Math.sqrt(n * p * q) - 4.6 * q) + 0.5;
  const left = midpoint - halfWidth, right = midpoint + halfWidth;
  const height = 0.134 + 20.5 / (15.3 + mode);
  const a = (centre - left) / (centre - left * p), b = (right - centre) / (right * q);
  const leftRate = a * (1 + a / 2), rightRate = b * (1 + b / 2);
  const rectangle = halfWidth * (1 + 2 * height), leftTail = rectangle + height / leftRate;
  const area = leftTail + height / rightRate, odds = p / q;
  for (;;) {
    const u = rng() * area;
    let v = rng(), k: number;
    // The triangle lies wholly beneath the PMF envelope and accepts immediately.
    if (u <= halfWidth) return Math.floor(midpoint - halfWidth * v + u);
    if (u <= rectangle) {
      const x = left + (u - halfWidth) / height;
      v = v * height + 1 - Math.abs(midpoint - x) / halfWidth;
      if (v > 1 || v <= 0) continue;
      k = Math.floor(x);
    } else if (u <= leftTail) {
      if (v === 0) continue;
      k = Math.floor(left + Math.log(v) / leftRate);
      if (k < 0) continue;
      v *= (u - rectangle) * leftRate;
    } else {
      if (v === 0) continue;
      k = Math.floor(right - Math.log(v) / rightRate);
      if (k > n) continue;
      v *= (u - leftTail) * rightRate;
    }
    const distance = k - mode;
    if (Math.abs(distance) <= 20) {
      let ratio = 1;
      for (let j = mode + 1; j <= k; j++) ratio *= ((n - j + 1) / j) * odds;
      for (let j = k + 1; j <= mode; j++) ratio /= ((n - j + 1) / j) * odds;
      if (v <= ratio) return k;
    } else {
      const x = k + 1, z = n - mode + 1, w = n - k + 1;
      const logRatio = midpoint * Math.log1p(-distance / x)
        + (n - mode + 0.5) * Math.log1p(distance / w)
        + distance * Math.log((w / x) * odds)
        + stirlingCorrection(mode + 1) + stirlingCorrection(z)
        - stirlingCorrection(x) - stirlingCorrection(w);
      if (Math.log(v) <= logRatio) return k;
    }
  }
}

/** Exact binomial sampling (up to floating-point arithmetic), with O(np)
 * geometric waiting-time inversion for np <= 30 after reflection and BTPE
 * otherwise. Rng supplies independent uniforms in [0, 1). */
export function binomial(n: number, p: number, rng: Rng): number {
  if (!Number.isSafeInteger(n) || n < 0 || !Number.isFinite(p) || p < 0 || p > 1) throw new RangeError('Invalid binomial parameters');
  if (p === 0 || n === 0) return 0;
  if (p === 1) return n;
  if (p > 0.5) return n - binomial(n, 1 - p, rng);
  if (n * p <= 30) {
    // Invert geometric inter-success waiting times. Unlike subtractive binomial
    // CDF inversion, this cannot exhaust accumulated mass in the far upper tail
    // and needs no tail cutoff/restart. log1p preserves tiny p and uniforms.
    const logFailure = Math.log1p(-p);
    let remaining = n, k = 0;
    while (remaining > 0) {
      const failures = Math.floor(Math.log1p(-rng()) / logFailure);
      if (failures >= remaining) return k;
      remaining -= failures + 1;
      k++;
    }
    return k;
  }
  return binomialBtpe(n, p, rng);
}
export function multinomial(n: number, probabilities: readonly number[], rng: Rng): number[] {
  if (!Number.isSafeInteger(n) || n < 0) throw new RangeError('Invalid multinomial total');
  if (!probabilities.length || probabilities.some(p => !Number.isFinite(p) || p < 0) || !(sum(probabilities) > 0)) throw new RangeError('Invalid category probabilities');
  let remaining = n, mass = sum(probabilities);
  return probabilities.map((p, i) => {
    const k = !remaining || !p ? 0 : i === probabilities.length - 1 || mass <= p ? remaining : binomial(remaining, Math.max(0, Math.min(1, p / mass)), rng);
    remaining -= k; mass -= p;
    return k;
  });
}
