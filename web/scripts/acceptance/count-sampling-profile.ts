/** Compact numerical benchmark, not an election acceptance campaign. */
import { mkdir, writeFile } from 'node:fs/promises';
import { dirname, resolve } from 'node:path';
import { COUNT_SAMPLER_VERSION, binomial, multinomial } from '../../src/lib/politics/reform-2026/generation-math';
import { FORECAST_STREAM_VERSION, INDEPENDENT_FORECAST_STREAM_VERSION, forecastRandom, independentForecastRandom } from '../../src/lib/politics/reform-2026/vote-share/forecast-random';
import { baselineBinomial, baselineMultinomial } from '../../tests/fixtures/count-sampling-baseline';

const args = process.argv.slice(2);
if (args.length && (args.length !== 2 || args[0] !== '--output')) throw new Error('Use [--output DIRECTORY]');
const directory = resolve(args[1] ?? `../data/derived/count-sampling/${new Date().toISOString().replaceAll(/[:.]/g, '-')}`);
await mkdir(dirname(directory), { recursive: true });
await mkdir(directory, { recursive: false });
const summaryFile = resolve(directory, 'profile.summary.json');
const repetitions = 9, samples = 600;
const variants = [
  { id: 'copula-recursive', stream: forecastRandom, sample: baselineMultinomial, binomial: baselineBinomial },
  { id: 'direct-recursive', stream: independentForecastRandom, sample: baselineMultinomial, binomial: baselineBinomial },
  { id: 'direct-btpe', stream: independentForecastRandom, sample: multinomial, binomial },
] as const;
const weights = [0.35, 0.23, 0.15, 0.09, 0.04, 0.035, 0.025, 0.02, 0.015, 0.012, 0.01, 0.008, 0.006, 0.004, 0.002, 0.001, 0, 0.0001];
const total = weights.reduce((a, b) => a + b, 0), probabilities = weights.map(p => p / total);
const rows: { kernel: string; n: number; p?: number; variant: string; milliseconds: number[]; medianMs: number; checksum: number }[] = [];
const summary = { schemaVersion: 1, status: 'running', seed: 'proposal-1-profile', node: process.version,
  versions: { copula: FORECAST_STREAM_VERSION, direct: INDEPENDENT_FORECAST_STREAM_VERSION, sampler: COUNT_SAMPLER_VERSION,
    baseline: '30581236d7923fdcc6890b0cfe321963bc3700a0' },
  scope: 'Synthetic numerical kernels in one Node process. Includes stream factory costs. No full generator, workers, scrutiny, IPC or browser/RAM measurement.',
  repetitions, samples, probabilities, rows, error: null as string | null };
const save = () => writeFile(summaryFile, JSON.stringify(summary, null, 2) + '\n');
const median = (xs: number[]) => [...xs].sort((a, b) => a - b)[Math.floor(xs.length / 2)];
await save();
try {
  const cases = [100, 10000, 1000000].map(n => ({ kernel: 'multinomial', n, p: undefined as number | undefined }));
  cases.push(...[[32, 0.1], [10000, 0.001], [10000, 0.003], [10000, 0.00301], [1000000, 0.3]]
    .map(([n, p]) => ({ kernel: 'binomial', n, p })));
  for (const test of cases) {
    const measurements = variants.map(variant => ({ ...test, variant: variant.id, milliseconds: [] as number[], medianMs: 0, checksum: 0 }));
    for (let repeat = -2; repeat < repetitions; repeat++) {
      // Rotate order; each variant receives two untimed warmup batches.
      for (let offset = 0; offset < variants.length; offset++) {
        const index = (repeat + 3 + offset) % variants.length, variant = variants[index], row = measurements[index];
        const start = performance.now();
        let checksum = 0;
        for (let id = 0; id < samples; id++) {
          const chamber = id % 2 ? 'camera' : 'senato';
          const rng = variant.stream(summary.seed, id, 'synthetic:' + test.n, chamber);
          if (test.p === undefined) {
            const counts = variant.sample(test.n, probabilities, rng.uniform);
            if (counts.reduce((a, b) => a + b, 0) !== test.n) throw new Error('Conservation failure');
            checksum += counts.reduce((a, b, j) => a + b * (j + 1), 0);
          } else checksum += variant.binomial(test.n, test.p, rng.uniform);
        }
        const elapsed = performance.now() - start;
        if (repeat >= 0) row.milliseconds.push(elapsed);
        if (repeat >= 0 && row.checksum !== 0 && row.checksum !== checksum) throw new Error('Nondeterministic numerical replay');
        row.checksum = checksum;
      }
    }
    for (const row of measurements) row.medianMs = median(row.milliseconds);
    rows.push(...measurements);
    console.log(`[counts] ${test.kernel} n=${test.n}${test.p === undefined ? '' : ` p=${test.p}`}: ${measurements.map(r => `${r.variant}=${r.medianMs.toFixed(2)}ms`).join(', ')}`);
    await save();
  }
  summary.status = 'complete';
} catch (error) {
  summary.status = 'failed'; summary.error = String(error); process.exitCode = 1;
} finally {
  await save(); console.log(`[counts] ${summary.status}; ${summaryFile}`);
}
