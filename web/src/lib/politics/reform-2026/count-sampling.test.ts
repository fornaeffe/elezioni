import { describe, expect, it } from 'vitest';
import { createSeededRng } from '../../core/rng';
import { binomial, multinomial } from './generation-math';
import { independentForecastRandom } from './vote-share/forecast-random';

/** Independent oracle: convolve n Bernoulli PMFs, without factorials, inversion
 * or the rejection sampler's mode/acceptance formula. Only small n need this. */
function bernoulliConvolution(n: number, p: number): number[] {
  const pmf = Array(n + 1).fill(0) as number[];
  pmf[0] = 1;
  for (let trial = 0; trial < n; trial++)
    for (let k = trial + 1; k >= 0; k--)
      pmf[k] = pmf[k] * (1 - p) + (k ? pmf[k - 1] * p : 0);
  return pmf;
}

describe('exact count sampling', () => {
  it('validates parameters and consumes no uniforms at deterministic endpoints', () => {
    const unused = () => { throw new Error('Unexpected random draw'); };
    expect(binomial(0, 0.4, unused)).toBe(0);
    expect(binomial(100, 0, unused)).toBe(0);
    expect(binomial(100, 1, unused)).toBe(100);
    expect(multinomial(100, [0, 7, 0], unused)).toEqual([0, 100, 0]);
    expect(multinomial(0, [1, 2], unused)).toEqual([0, 0]);
    for (const n of [-1, 0.5, Infinity, Number.MAX_SAFE_INTEGER + 1]) {
      expect(() => binomial(n, 0, unused)).toThrow(RangeError);
      expect(() => multinomial(n, [1], unused)).toThrow(RangeError);
    }
    for (const p of [-0.01, 1.01, NaN, Infinity]) expect(() => binomial(2, p, unused)).toThrow(RangeError);
    for (const ps of [[], [0, 0], [1, -1], [NaN]]) expect(() => multinomial(2, ps, unused)).toThrow(RangeError);
  });

  it.each([[1, 0.2], [32, 0.49], [60, 0.5], [61, 0.5], [128, 0.25], [512, 0.49], [128, 0.75]])(
    'matches the entire Bernoulli-convolution CDF: n=%s, p=%s', (n, p) => {
      const pmf = bernoulliConvolution(n, p), samples = 40000, observed = Array(n + 1).fill(0) as number[];
      const rng = independentForecastRandom('count-cdf', n, String(p), 'camera');
      for (let i = 0; i < samples; i++) observed[binomial(n, p, rng.uniform)]++;
      let expectedCdf = 0, observedCdf = 0;
      for (let k = 0; k <= n; k++) {
        expectedCdf += pmf[k]; observedCdf += observed[k];
        // Fixed seeds; simultaneous conservative envelope includes both tails.
        const tolerance = 6 * Math.sqrt(expectedCdf * Math.max(0, 1 - expectedCdf) / samples) + 3 / samples;
        expect(Math.abs(observedCdf / samples - expectedCdf)).toBeLessThan(tolerance);
      }
    }
  );

  it.each([[1000000, 1e-10], [1000000, 0.00003], [1000000, 0.00003001],
    [1000000, 0.0001], [1000000, 0.3], [200000000, 0.5], [1000000, 0.9999],
    [Number.MAX_SAFE_INTEGER, 1e-12], [Number.MAX_SAFE_INTEGER, 0.4]])(
    'preserves moments and integer support at scale: n=%s, p=%s', (n, p) => {
      const rng = independentForecastRandom('count-moments', 7, `${n}:${p}`, 'senato');
      const samples = 30000, mean = n * p, variance = n * p * (1 - p);
      let deviations = 0, squares = 0;
      for (let i = 0; i < samples; i++) {
        const value = binomial(n, p, rng.uniform), deviation = value - mean;
        if (!Number.isSafeInteger(value) || value < 0 || value > n) throw new Error('Invalid binomial support');
        deviations += deviation; squares += deviation * deviation;
      }
      expect(Math.abs(deviations / samples)).toBeLessThan(6 * Math.sqrt(variance / samples));
      // Fourth central binomial moment: 3 v^2 + v (1 - 6 p q).
      const varianceError = Math.sqrt((2 * variance ** 2 + variance * (1 - 6 * p * (1 - p))) / samples);
      expect(Math.abs(squares / samples - variance)).toBeLessThan(6 * varianceError);
    }
  );

  it('handles uniforms at zero and in the far inversion tail without truncating the support', () => {
    expect(binomial(8, 0.001, () => 0)).toBe(8);
    // Extremal representable uniforms must never exhaust a cumulative PMF.
    for (const n of [10, 100, 10000, 1e6, 1e9, Number.MAX_SAFE_INTEGER])
      for (const mean of [0.01, 0.1, 1, 10, 20, 30]) {
        const p = mean / n;
        if (p <= 0.5) expect(binomial(n, p, () => 1 - 2 ** -53)).toBe(0);
      }
    let zeroTailDraw = true;
    const rng = createSeededRng('zero-tail');
    // Initial proposal in the outermost tail with v=0 must be rejected.
    let calls = 0;
    const draw = () => { calls++; if (calls === 1) return 1 - 2 ** -32; if (zeroTailDraw) { zeroTailDraw = false; return 0; } return rng(); };
    const value = binomial(1000, 0.3, draw);
    expect(Number.isInteger(value) && value >= 0 && value <= 1000).toBe(true);
    expect(calls).toBeGreaterThan(2);
  });

  it('preserves multinomial means, variances, negative covariance, zeros and totals', () => {
    const p = [0, 0.001, 0.099, 0.3, 0.6], n = 20000, samples = 25000;
    const rng = independentForecastRandom('multinomial-law', 5, 'physical-cell', 'camera');
    const sums = p.map(() => 0), cross = p.map(() => p.map(() => 0));
    for (let i = 0; i < samples; i++) {
      const row = multinomial(n, p, rng.uniform);
      if (row.reduce((a, b) => a + b) !== n || row[0] !== 0 || row.some(x => !Number.isSafeInteger(x) || x < 0))
        throw new Error('Invalid multinomial support');
      const d = row.map((x, j) => x - n * p[j]);
      d.forEach((x, j) => { sums[j] += x; d.forEach((y, k) => cross[j][k] += x * y); });
    }
    p.forEach((pj, j) => {
      const variance = n * pj * (1 - pj);
      expect(Math.abs(sums[j] / samples)).toBeLessThanOrEqual(6 * Math.sqrt(variance / samples));
      p.forEach((pk, k) => {
        const expected = j === k ? variance : -n * pj * pk;
        const tolerance = 7 * Math.sqrt((variance * n * pk * (1 - pk) + expected ** 2) / samples);
        expect(Math.abs(cross[j][k] / samples - expected)).toBeLessThanOrEqual(tolerance);
      });
    });
  });
});
