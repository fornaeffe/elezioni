import type { Chamber } from './scenario/schema';
import { aggregateMajorityTotals, evaluateMajority, majoritySampleCount, majorityUnitValue, type MajorityCatalogue, type MajorityProbability, type MajorityResult, type SeatObservation } from './majority';

export interface MajoritySeatSeries { confirmed: Float64Array; missing: Uint8Array }
export type MajoritySamples = Map<string, Partial<Record<Chamber, MajoritySeatSeries>>>;
export const DEFAULT_MAJORITY_LEVELS = [0.5, 0.8, 0.95];
export interface MajorityProposal {
    result: MajorityResult;
    levels: number[];
    removals: { ids: string[]; probability: MajorityProbability }[];
    splitCoalitions: string[];
}
export interface MajoritySearchUpdate {
    phase: 'loading' | 'searching';
    evaluated: number;
    found: number;
    /** Newly certified proposals only, never a partial evaluation of a proposal. */
    proposals: MajorityProposal[];
}
export type MajoritySearchListener = (update: MajoritySearchUpdate) => void;
export interface MajoritySearchResult {
    catalogue: MajorityCatalogue;
    levels: number[];
    respectCoalitions: boolean;
    proposals: MajorityProposal[];
    evaluated: number;
    status: 'complete' | 'interrupted';
    uncertain: boolean;
}
export function majorityLevels(values: readonly number[] = DEFAULT_MAJORITY_LEVELS): number[] {
    if (!values.length || values.some(v => !Number.isFinite(v) || v <= 0 || v > 1))
        throw new Error('Probability levels must be greater than zero and at most one');
    return [...new Set(values)].sort((a, b) => a - b);
}
export function parseMajorityLevels(value: string) {
    return majorityLevels(value.trim().split(/[;\s]+/).map(v => Number(v.replace(',', '.')) / 100));
}
export function probabilityBounds(p: MajorityProbability, n: number) {
    return { lower: p.wins / n, upper: (n - p.losses) / n };
}
/** Monotone probability gain, including the uncertainty of both selections. */
export function majorityProbabilityGain(own: MajorityProbability, previous: MajorityProbability, n: number) {
    const a = probabilityBounds(own, n), b = probabilityBounds(previous, n);
    return { lower: Math.max(0, a.lower - b.upper), upper: Math.max(0, a.upper - b.lower) };
}
export const proposalKey = (ids: readonly string[]) => JSON.stringify([...ids].sort());
export const isSearchInterruption = (error: unknown) => error instanceof Error && error.name === 'AbortError';

/** Maximal admissible proper subsets: within one coalition remove individual
 * units; in mixed agreements remove whole coalition blocks or autonomous units.
 * Every admissible proper subset is contained in at least one such reduction. */
function removalGroups(c: MajorityCatalogue, ids: string[], respectCoalitions: boolean): string[][] {
    const units = ids.map(id => c.units.find(u => u.id === id)!);
    if (!respectCoalitions || (units[0]?.coalition && units.every(u => u.coalition === units[0].coalition)))
        return ids.map(id => [id]);
    const groups = new Map<string, string[]>();
    for (const u of units) {
        const key = JSON.stringify(u.coalition ? ['coalition', u.coalition] : ['unit', u.id]);
        const group = groups.get(key) ?? [];
        group.push(u.id); groups.set(key, group);
    }
    return [...groups.values()];
}

/** Enumerates all certifiable inclusion-minimal winning sets for each level.
 * Seat counts are nonnegative: a winning set's proper supersets cannot be minimal.
 * Optimistic bounds and already-certified subsets prune without excluding a minimum.
 * Seat storage is O(U*N); candidate evaluations are not retained.
 */
export async function searchMajorities(c: MajorityCatalogue, samples: MajoritySamples, options: {
    levels?: readonly number[];
    respectCoalitions?: boolean;
    checkpoint?: () => Promise<void>;
    onUpdate?: MajoritySearchListener;
} = {}): Promise<MajoritySearchResult> {
    const levels = majorityLevels(c.simulation === undefined ? options.levels : [1]);
    const n = majoritySampleCount(c);
    const respectCoalitions = options.respectCoalitions ?? true;
    // Visit promising units early; this is discovery order, never a final ranking.
    const units = [...c.units].sort((a, b) => {
        const weight = (u: typeof a) => Math.min(...c.chambers.map(ch => (majorityUnitValue(c, u, ch).value ?? 0) / c.seats[ch]!));
        return weight(b) - weight(a) || (a.id < b.id ? -1 : a.id > b.id ? 1 : 0);
    }).filter(u => c.chambers.some(ch => {
        const s = samples.get(u.id)![ch]!;
        return s.confirmed.some(v => v > 0) || s.missing.some(v => v !== 0);
    }));
    const totals = new Map(c.chambers.map(ch => [ch, { confirmed: new Float64Array(n), missing: new Uint32Array(n) }]));
    const proposals = new Map<string, MajorityProposal>();
    let evaluated = 0, pending: MajorityProposal[] = [], lastUpdate = -Infinity, lastYield = performance.now();
    const flush = (force = false) => {
        const now = performance.now();
        if (force || now - lastUpdate >= 100) {
            options.onUpdate?.({ phase: 'searching', evaluated, found: proposals.size, proposals: pending });
            pending = []; lastUpdate = now;
        }
    };
    const checkpoint = async (force = false) => {
        if (force || performance.now() - lastYield >= 16) {
            flush();
            await options.checkpoint?.();
            lastYield = performance.now();
        }
    };
    const apply = (ids: readonly string[], sign: number) => {
        for (const id of ids) for (const ch of c.chambers) {
            const s = samples.get(id)![ch]!, t = totals.get(ch)!;
            for (let i = 0; i < n; i++) {
                t.confirmed[i] += sign * s.confirmed[i];
                t.missing[i] += sign * s.missing[i];
            }
        }
    };
    const read = (ch: Chamber, simulation: number): SeatObservation => {
        const t = totals.get(ch)!, at = simulation - 1;
        return { confirmed: t.confirmed[at], exact: t.missing[at] ? null : t.confirmed[at] };
    };
    const evaluate = async () => {
        await checkpoint();
        evaluated++;
        return evaluateMajority(c, read);
    };
    const certify = async (ids: string[], probability: MajorityProbability) => {
        const key = proposalKey(ids);
        if (proposals.has(key)) return;
        const removals: MajorityProposal['removals'] = [];
        for (const group of removalGroups(c, ids, respectCoalitions)) {
            apply(group, -1);
            try { removals.push({ ids: group, probability: await evaluate() }); }
            finally { apply(group, 1); }
        }
        const own = probabilityBounds(probability, n);
        // A missing result must not certify that a member is dispensable or essential.
        const minimal = levels.filter(q => own.lower >= q && removals.every(w => probabilityBounds(w.probability, n).upper < q));
        if (!minimal.length) return;
        const chosen = new Set(ids);
        const splitCoalitions = c.coalitions.filter(co => {
            const members = c.units.filter(u => u.coalition === co.id);
            return members.some(u => chosen.has(u.id)) && members.some(u => !chosen.has(u.id));
        }).map(co => co.id);
        const proposal: MajorityProposal = { result: aggregateMajorityTotals(c, [...ids].sort(), read), levels: minimal, removals, splitCoalitions };
        proposals.set(key, proposal); pending.push(proposal);
        flush(proposals.size === 1);
    };
    const coalitionIds = [...new Set(c.units.flatMap(u => u.coalition ? [u.coalition] : []))];
    const internal = coalitionIds.map(co => units.filter(u => u.coalition === co).map(u => [u.id])).filter(group => group.length);
    // Keep even zero-seat members in whole coalition blocks: structural completeness
    // depends on scenario membership, not on their simulated seat contribution.
    const blocks = [...coalitionIds.filter(co => units.some(u => u.coalition === co)).map(co => c.units.filter(u => u.coalition === co).map(u => u.id)),
        ...units.filter(u => !u.coalition).map(u => [u.id])];
    const domains = respectCoalitions ? [...internal, blocks] : [units.map(u => [u.id])];
    const seeds = [...units.map(u => [u.id]), ...internal.map(group => group.flat())];
    // Whole scenario subjects first; exhaustive list recompositions follow below.
    for (let i = 0; i < blocks.length; i++) for (let j = i + 1; j < blocks.length; j++) seeds.push([...blocks[i], ...blocks[j]]);
    seeds.push(blocks.flat());
    let status: MajoritySearchResult['status'] = 'complete';
    try {
        await checkpoint(true);
        for (const q of levels) {
            for (const seed of seeds) {
                if (!seed.length) continue;
                let ids = [...seed];
                apply(ids, 1);
                try {
                    let p = await evaluate();
                    if (probabilityBounds(p, n).lower < q) continue;
                    // Recompute removals after shrinking: a mixed agreement can become
                    // a single coalition, where individual members are removable again.
                    let shrunk: boolean;
                    do {
                        shrunk = false;
                        for (const group of removalGroups(c, ids, respectCoalitions).reverse()) {
                            apply(group, -1);
                            let keepRemoved = false;
                            try {
                                const reduced = await evaluate();
                                if (probabilityBounds(reduced, n).lower >= q) {
                                    ids = ids.filter(id => !group.includes(id)); p = reduced; keepRemoved = true; shrunk = true;
                                }
                            } finally { if (!keepRemoved) apply(group, 1); }
                            if (shrunk) break;
                        }
                    } while (shrunk);
                    await certify(ids, p);
                } finally { apply(ids, -1); }
            }
            const walk = async (domain: string[][], at: number, ids: string[]): Promise<void> => {
                await checkpoint();
                if ([...proposals.values()].some(p => p.levels.includes(q) && p.result.ids.every(id => ids.includes(id)))) return;
                const p = await evaluate();
                if (probabilityBounds(p, n).lower >= q) { await certify(ids, p); return; }
                if (at === domain.length) return;
                const remaining = domain.slice(at).flat();
                apply(remaining, 1);
                let possible: MajorityProbability;
                try { possible = await evaluate(); } finally { apply(remaining, -1); }
                if (probabilityBounds(possible, n).upper < q) return;
                for (let i = at; i < domain.length; i++) {
                    const group = domain[i];
                    apply(group, 1);
                    try { await walk(domain, i + 1, [...ids, ...group]); } finally { apply(group, -1); }
                }
            };
            for (const domain of domains) await walk(domain, 0, []);
        }
        await checkpoint(true);
    } catch (error) {
        if (!isSearchInterruption(error)) { flush(true); throw error; }
        status = 'interrupted';
    }
    flush(true);
    return { catalogue: c, levels, respectCoalitions, proposals: [...proposals.values()], evaluated, status,
        uncertain: [...samples.values()].some(byCh => c.chambers.some(ch => byCh[ch]!.missing.some(v => v !== 0))) };
}

export interface MajorityFamily { root: MajorityProposal; extensions: MajorityProposal[]; shared: { proposal: MajorityProposal; owner: MajorityProposal }[] }
/** Inclusion families; a shared extension has one card and links from its other roots. */
export function majorityFamilies(proposals: readonly MajorityProposal[]): MajorityFamily[] {
    const positions = new Map<string, bigint>();
    const indexed = proposals.map((proposal, order) => ({ proposal, order, size: proposal.result.ids.length,
        mask: proposal.result.ids.reduce((mask, id) => {
            if (!positions.has(id)) positions.set(id, 1n << BigInt(positions.size));
            return mask | positions.get(id)!;
        }, 0n) }));
    type Entry = typeof indexed[number];
    const bySize = new Map<number, Entry[]>();
    for (const entry of indexed) {
        const group = bySize.get(entry.size) ?? [];
        group.push(entry); bySize.set(entry.size, group);
    }
    const roots: Entry[] = [];
    // Equal-size proposals cannot contain one another. Only earlier, smaller
    // roots need testing; any non-root subset already contains such a root.
    for (const [, group] of [...bySize].sort(([a], [b]) => a - b))
        roots.push(...group.filter(p => !roots.some(root => (root.mask & p.mask) === root.mask)));
    roots.sort((a, b) => a.order - b.order);
    const rootOrders = new Set(roots.map(r => r.order));
    const families: MajorityFamily[] = roots.map(r => ({ root: r.proposal, extensions: [], shared: [] }));
    for (const entry of indexed) {
        if (rootOrders.has(entry.order)) continue;
        const parents = families.filter((_, i) => roots[i].size < entry.size && (roots[i].mask & entry.mask) === roots[i].mask);
        if (!parents.length) continue;
        parents[0].extensions.push(entry.proposal);
        for (const f of parents.slice(1)) f.shared.push({ proposal: entry.proposal, owner: parents[0].root });
    }
    return families;
}
