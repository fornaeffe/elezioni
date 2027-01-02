import { describe, expect, it } from 'vitest';
import { fitRandom } from './random';
import { FORECAST_STREAM_VERSION, INDEPENDENT_FORECAST_STREAM_VERSION, forecastRandom, independentForecastRandom, normalCdf } from './forecast-random';

describe('independent count streams and Gaussian copula streams', () => {
  it('uses direct open-interval uniforms and separates entities, chambers and simulation IDs', () => {
    const direct = independentForecastRandom('seed', 8, 'cell', 'camera');
    const underlying = fitRandom(JSON.stringify([INDEPENDENT_FORECAST_STREAM_VERSION, 'seed', 8, 'camera']), 'cell:uniform');
    const expected = Array.from({ length: 20 }, () => underlying.uniform());
    expect(Array.from({ length: 20 }, () => direct.uniform())).toEqual(expected);
    for (const [id, cell, ch] of [[8, 'cell', 'senato'], [9, 'cell', 'camera'], [8, 'other', 'camera']] as const)
      expect(independentForecastRandom('seed', id, cell, ch).uniform()).not.toBe(expected[0]);
    const replay = independentForecastRandom('seed', 8, 'cell', 'camera');
    for (let i = 0; i < 50; i++) replay.normal();
    expect(Array.from({ length: 20 }, () => replay.uniform())).toEqual(expected);
    expect(() => independentForecastRandom('s', -1, 'e', 'camera')).toThrow(RangeError);
    expect(() => direct.integer(0)).toThrow(RangeError);
  });

  it('preserves the original normal and uniform copula draws, including signed/end-point correlations', () => {
    for (const rho of [-1, -0.8, 0, 0.8, 1]) for (const chamber of ['camera', 'senato'] as const) {
      const actual = forecastRandom('copula', 4, 'field', chamber, rho);
      const key = JSON.stringify([FORECAST_STREAM_VERSION, 'copula', 4]);
      const common = { normal: fitRandom(key, 'field:normal:common'), uniform: fitRandom(key, 'field:uniform:common') };
      const residual = { normal: fitRandom(key, 'field:normal:residual'), uniform: fitRandom(key, 'field:uniform:residual') };
      for (let i = 0; i < 100; i++) {
        const draw = (kind: 'normal' | 'uniform') => {
          const x = common[kind].normal();
          return chamber === 'camera' ? x : rho * x + Math.sqrt(1 - rho ** 2) * residual[kind].normal();
        };
        expect(actual.normal()).toBe(draw('normal'));
        expect(actual.uniform()).toBe(Math.max(2 ** -53, Math.min(1 - 2 ** -53, normalCdf(draw('uniform')))));
      }
    }
  });

  it('has uniform marginals and independent chamber count innovations', () => {
    const c = independentForecastRandom('uniform-law', 1, 'same-cell', 'camera');
    const s = independentForecastRandom('uniform-law', 1, 'same-cell', 'senato');
    const n = 40000, bins = Array(10).fill(0) as number[];
    let cm = 0, sm = 0, cv = 0, sv = 0, covariance = 0;
    for (let i = 0; i < n; i++) {
      const a = c.uniform(), b = s.uniform();
      if (!(a > 0 && a < 1 && b > 0 && b < 1)) throw new Error('Uniform endpoint');
      bins[Math.floor(a * 10)]++;
      cm += a; sm += b; cv += (a - 0.5) ** 2; sv += (b - 0.5) ** 2; covariance += (a - 0.5) * (b - 0.5);
    }
    expect(Math.abs(cm / n - 0.5)).toBeLessThan(0.008);
    expect(Math.abs(sm / n - 0.5)).toBeLessThan(0.008);
    expect(Math.abs(cv / n - 1 / 12)).toBeLessThan(0.003);
    expect(Math.abs(sv / n - 1 / 12)).toBeLessThan(0.003);
    expect(Math.abs(covariance / n)).toBeLessThan(0.003);
    for (const bin of bins) expect(Math.abs(bin - n / 10)).toBeLessThan(6 * Math.sqrt(n * 0.1 * 0.9));
  });
});
