import { resolve } from 'node:path';
import { parsePoliticsScenario } from '../../src/lib/politics/scenario/validation';
import { activeGenerator } from '../../src/lib/politics/scenario/registry';
import { REFORM } from '../../src/lib/politics/scenario/schema';
import type { VoteEffectCommitEvidence, VoteEffectSessionView } from '../../src/lib/politics/vote-effect/session';

export const baselineColleges = { camera: 'camera:P:080001', senato: 'senato:P:080001' };
export function voteEffectCampaignSettings(env: NodeJS.ProcessEnv = process.env) {
  const smoke = env.VE_RESOURCE_SMOKE === '1', preflight = env.VE_RESOURCE_PREFLIGHT === '1', hours = Number(env.VE_RESOURCE_TIMEOUT_HOURS ?? 12);
  if (smoke && preflight) throw new Error('Select either constructed smoke or production preflight');
  if (!Number.isFinite(hours) || hours <= 0 || hours > 48) throw new Error('VE_RESOURCE_TIMEOUT_HOURS must be > 0 and <= 48');
  return { smoke, preflight, simulations: smoke ? 2 : 1000, workers: smoke ? 1 : 4, timeoutMs: smoke || preflight ? 120000 : hours * 3600000,
    base: '/elezioni', port: 4195, sampleMs: 5000 };
}
export function voteEffectCampaignFiles(directory: string) {
  return Object.fromEntries(Object.entries({ summary: 'campaign.summary.json', receipt: 'campaign.json', samples: 'samples.jsonl',
    evidence: 'evidence.jsonl', result: 'analysis.json', scenario: 'scenario.json', csv: 'analysis.csv',
    log: 'browser.log', tests: 'playwright.json', buildLog: 'build.log', profile: 'chrome-profile' })
    .map(([key, file]) => [key, resolve(directory, file)])) as Record<'summary' | 'receipt' | 'samples' | 'evidence' | 'result' | 'scenario' | 'csv' | 'log' | 'tests' | 'buildLog' | 'profile', string>;
}
export function voteEffectBaselineScenario(input: unknown, simulations = 1000, workers = 4) {
  const scenario = parsePoliticsScenario(input);
  if (scenario.selection.scrutiny.id !== REFORM || activeGenerator(scenario).id !== 'M02' || scenario.renewal !== 'joint')
    throw new Error('The initial baseline requires the authored joint reform/M02 scenario');
  return { ...scenario, execution: { ...scenario.execution, simulations, workers: { kind: 'fixed' as const, count: workers } } };
}
export function timingDistribution(values: readonly number[]) {
  if (!values.length) return null;
  if (values.some(n => !Number.isFinite(n) || n < 0)) throw new Error('Invalid measured duration');
  const sorted = [...values].sort((a, b) => a - b);
  return { count: values.length, sumMs: values.reduce((a, b) => a + b, 0), minMs: sorted[0],
    medianMs: (sorted[Math.floor((sorted.length - 1) / 2)] + sorted[Math.floor(sorted.length / 2)]) / 2,
    p95Ms: sorted[Math.ceil(sorted.length * .95) - 1], maxMs: sorted.at(-1)! };
}
/** Evidence is streamed to disk separately; only small distributions and ID
 * membership are retained here. No generated votes or legal inputs. */
export class VoteEffectCampaignEvidence {
  readonly ids = { planning: [] as number[], analysis: [] as number[] };
  readonly diagnostics: { phase: string; simulation: number; stage: string; listId?: string; errors: number; warnings: number }[] = [];
  private readonly timings = new Map<string, number[]>();
  add(row: VoteEffectCommitEvidence) {
    const ids = this.ids[row.phase];
    if (row.simulation !== ids.length + 1) throw new Error(`Non-contiguous ${row.phase} evidence: ${row.simulation}`);
    ids.push(row.simulation);
    const add = (name: string, value: number) => {
      const key = `${row.phase}.${name}`, values = this.timings.get(key) ?? []; values.push(value); this.timings.set(key, values);
    };
    for (const [key, ms] of Object.entries(row.timings)) add(key, ms);
    if (row.work) {
      for (const name of ['votesMs', 'assemblyMs', 'ballotCountsMs', 'baseScrutinyMs'] as const) add(name, row.work[name]);
      for (const a of row.work.alternatives) {
        add(`list:${a.listId}.perturbationMs`, a.perturbationMs);
        if (a.scrutinyCalls) add(`list:${a.listId}.scrutinyMs`, a.scrutinyMs);
      }
    }
    for (const d of row.diagnostics) this.diagnostics.push({ phase: row.phase, simulation: row.simulation, stage: d.stage,
      listId: d.listId, errors: (d.error ? 1 : 0) + (d.warnings?.filter(w => w.severity === 'error').length ?? 0),
      warnings: d.warnings?.filter(w => w.severity === 'warning').length ?? 0 });
  }
  summary() { return { counts: { planning: this.ids.planning.length, analysis: this.ids.analysis.length },
    errorGroups: this.diagnostics.filter(d => d.errors > 0).length,
    warningGroups: this.diagnostics.filter(d => d.warnings > 0).length,
    workerTime: Object.fromEntries([...this.timings].map(([key, values]) => [key, timingDistribution(values)])) }; }
}
export function voteEffectCampaignEvents(view: VoteEffectSessionView) {
  return view.statistics?.alternatives.map(a => ({ listId: a.listId,
    cells: a.measures.map((m, i) => ({ scope: view.layout.scopes[view.layout.cells[i].scope].id,
      unit: view.layout.units[view.layout.cells[i].unit].id, positive: m.positive.events, negative: m.negative.events,
      exactPairs: m.exactPairs, positiveUnknown: m.positive.unknown, negativeUnknown: m.negative.unknown })) })) ?? [];
}
