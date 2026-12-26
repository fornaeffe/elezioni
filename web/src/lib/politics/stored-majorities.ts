import type { StoredResult } from '../core/result-store';
import { samples } from '../core/statistics-cache';
import { ensureStatistics } from './reform-2026/stored-statistics';
import { REFORM, ROSATELLUM, type Chamber, type LawId, type PoliticsScenario } from './scenario/schema';
import { effectiveFilings } from './scenario/effective';
import { aggregateMajorityTotals, selection, suggestMajorities, type MajorityCatalogue, type MajorityUnit } from './majority';
import type { StatisticsOverview } from '../results/statistics';
type Term = {
    series: string;
    sign: number;
};
export interface MajoritySource {
    catalogue: MajorityCatalogue;
    terms: Map<string, Partial<Record<Chamber, Term[] | null>>>;
}
const key = (kind: string, owner: string) => `${kind}:${owner}`;
/** Domestic scope pinned by scrutiny v1.0.0, not inferred from filled seats. */
export function majoritySource(s: PoliticsScenario, law: string, version: string, overview: StatisticsOverview): MajoritySource {
    if (![REFORM, ROSATELLUM].includes(law) || version !== '1.0.0')
        throw new Error('Unsupported majority seat contract');
    const lawId = law as LawId;
    const chambers: Chamber[] = s.renewal === 'joint' ? ['camera', 'senato'] : [s.renewal];
    const terms: MajoritySource['terms'] = new Map();
    const units: MajorityUnit[] = s.subjects.lists.map(l => ({ id: `list:${l.id}`, name: l.name, kind: 'list', coalition: l.coalitionId, means: {}, minimum: false }));
    if (law === REFORM && overview.series.some(x => x.owner === 'unaffiliated'))
        units.push({ id: 'unaffiliated', name: 'Senza affiliazione dichiarata', kind: 'unaffiliated', coalition: null, means: {}, minimum: false });
    if (law === ROSATELLUM)
        for (const co of s.subjects.coalitions)
            units.push({ id: `uninominal:${co.id}`, name: `Uninominali sostenuti da ${co.name}`, kind: 'uninominal', coalition: co.id, means: {}, minimum: false });
    for (const u of units) {
        const byCh: Partial<Record<Chamber, Term[] | null>> = {};
        for (const ch of chambers) {
            const series = overview.series.filter(x => x.chamber === ch);
            const find = (kind: string, owner: string) => series.find(x => key(x.kind, x.owner) === key(kind, owner));
            const recipes: {
                kind: string;
                owner: string;
                sign: number;
            }[] = u.kind === 'uninominal'
                ? [{ kind: 'subject', owner: `coalition:${u.coalition}`, sign: 1 }, ...s.subjects.lists.filter(l => l.coalitionId === u.coalition).map(l => ({ kind: 'list', owner: `list:${l.id}`, sign: -1 }))]
                : [{ kind: law === ROSATELLUM && !u.coalition ? 'subject' : 'list', owner: u.id, sign: 1 }];
            // Filings certify a list absent from this chamber; missing observations alone never do.
            const list = s.subjects.lists.find(l => `list:${l.id}` === u.id);
            const filing = list ? s.lawSettings[lawId].filings.find(f => f.listId === list.id) : undefined;
            const absent = list && filing && !effectiveFilings(s, lawId, list.id).some(l => l.chamber === ch);
            const coalitionAbsent = u.kind === 'uninominal' && !s.subjects.coalitions.find(co => co.id === u.coalition)!.chambers.includes(ch);
            if (absent || coalitionAbsent) {
                byCh[ch] = [];
                u.means[ch] = 0;
                continue;
            }
            const found = recipes.filter(r => {
                if (r.sign >= 0)
                    return true;
                const member = s.subjects.lists.find(l => `list:${l.id}` === r.owner)!;
                const filed = s.lawSettings[lawId].filings.find(f => f.listId === member.id);
                return !filed || effectiveFilings(s, lawId, member.id).some(l => l.chamber === ch);
            }).map(r => ({ recipe: r, summary: find(r.kind, r.owner) }));
            if (found.some(f => !f.summary)) {
                byCh[ch] = null;
                u.minimum = true;
                continue;
            }
            byCh[ch] = found.map(f => ({ series: f.summary!.id, sign: f.recipe.sign }));
            const complete = found.every(f => f.summary!.electedKnown === overview.requested);
            // Differences are exact only when every operand is exact. Do not subtract lower bounds.
            if (u.kind === 'uninominal' && !complete) {
                u.minimum = true;
                continue;
            }
            u.means[ch] = found.reduce((sum, f) => sum + f.recipe.sign * (complete ? f.summary!.electedSum : f.summary!.confirmed), 0) / overview.requested;
            u.minimum ||= !complete;
        }
        terms.set(u.id, byCh);
    }
    return { catalogue: { units, chambers, requested: overview.requested, coalitions: s.subjects.coalitions.map(c => ({ id: c.id, name: c.name })), seats: { camera: 392, senato: 196 } }, terms };
}
export async function storedMajorities(record: StoredResult, ids?: string[], suggestions = false, checkpoint: () => Promise<void> = async () => { }) {
    const run = record.politics?.run;
    if (!run)
        throw new Error('Majority scenario metadata unavailable');
    const source = majoritySource(run.executedScenario, run.execution.scrutiny.id, run.execution.scrutiny.version, (await ensureStatistics(record)).overview);
    const { catalogue: c, terms } = source;
    if (!suggestions && ids === undefined)
        return c;
    const selections = suggestions ? await suggestMajorities(c, checkpoint) : [selection(c, ids ?? [])];
    // Stream one unit at a time into four finalist totals. Memory O(N),
    // independent of the number of lists/source series in each combination.
    const results = [];
    for (let offset = 0; offset < selections.length; offset += 4) {
        const batch = selections.slice(offset, offset + 4);
        const totals = batch.map(() => new Map(c.chambers.map(ch => [ch, {
                confirmed: new Float64Array(c.requested), missing: new Uint8Array(c.requested)
            }])));
        for (const id of new Set(batch.flat()))
            for (const ch of c.chambers) {
                const recipe = terms.get(id)![ch];
                const confirmed = new Float64Array(c.requested), known = new Uint32Array(c.requested);
                for (const term of recipe ?? []) {
                    let processed = 0;
                    for await (const p of samples(record.id, term.series)) {
                        const at = p.simulation - 1;
                        confirmed[at] += term.sign * (p.y ?? p.confirmed);
                        if (p.y !== null)
                            known[at]++;
                        if (++processed % 256 === 0)
                            await checkpoint();
                    }
                    await checkpoint();
                }
                for (let sim = 0; sim < c.requested; sim++) {
                    const exact = recipe != null && known[sim] === recipe.length;
                    const lower = recipe?.some(t => t.sign < 0) && !exact ? 0 : confirmed[sim];
                    if (lower < 0)
                        throw new Error('Inconsistent majority seat observations');
                    for (let index = 0; index < batch.length; index++)
                        if (batch[index].includes(id)) {
                            const target = totals[index].get(ch)!;
                            target.confirmed[sim] += lower;
                            if (!exact)
                                target.missing[sim] = 1;
                        }
                }
            }
        for (let index = 0; index < batch.length; index++)
            results.push(aggregateMajorityTotals(c, batch[index], (ch, sim) => {
                const target = totals[index].get(ch)!;
                const at = sim - 1;
                return { exact: target.missing[at] ? null : target.confirmed[at], confirmed: target.confirmed[at] };
            }));
    }
    return suggestions ? { catalogue: c, results, conservative: c.units.some(u => u.minimum) } : results[0];
}
