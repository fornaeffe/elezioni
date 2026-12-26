import type { Chamber } from './scenario/schema';
export interface MajorityUnit {
    id: string;
    name: string;
    kind: 'list' | 'uninominal' | 'unaffiliated';
    coalition: string | null;
    means: Partial<Record<Chamber, number>>;
    minimum: boolean;
}
export interface MajorityCatalogue {
    units: MajorityUnit[];
    chambers: Chamber[];
    requested: number;
    coalitions: {
        id: string;
        name: string;
    }[];
    seats: Partial<Record<Chamber, number>>;
}
export interface SeatObservation {
    exact: number | null;
    confirmed: number;
}
export interface MajorityProbability {
    wins: number;
    losses: number;
    unknown: number;
}
export interface MajorityChamber extends MajorityProbability {
    chamber: Chamber;
    seats: number;
    threshold: number;
    median: number | null;
    exact: number;
}
export interface MajorityResult {
    ids: string[];
    requested: number;
    chambers: MajorityChamber[];
    joint: MajorityProbability | null;
}
export const threshold = (seats: number) => Math.floor(seats / 2) + 1;
export function selection(catalogue: MajorityCatalogue, ids: readonly string[]) {
    const unique = [...new Set(ids)].sort();
    if (unique.some(id => !catalogue.units.some(u => u.id === id)))
        throw new Error('Invalid majority unit');
    return unique;
}
export function aggregateMajority(c: MajorityCatalogue, ids: string[], read: (id: string, chamber: Chamber, simulation: number) => SeatObservation): MajorityResult {
    ids = selection(c, ids);
    return aggregateMajorityTotals(c, ids, (chamber, sim) => {
        let total = 0, confirmed = 0, exact = true;
        for (const id of ids) {
            const o = read(id, chamber, sim);
            total += o.exact ?? 0;
            confirmed += o.exact ?? o.confirmed;
            exact &&= o.exact !== null;
        }
        return { exact: exact ? total : null, confirmed };
    });
}
export function aggregateMajorityTotals(c: MajorityCatalogue, ids: string[], read: (chamber: Chamber, simulation: number) => SeatObservation): MajorityResult {
    ids = selection(c, ids);
    const states: number[][] = [];
    const chambers = c.chambers.map(chamber => {
        const seats = c.seats[chamber]!;
        const t = threshold(seats);
        const values: number[] = [], outcomes: number[] = [];
        for (let sim = 1; sim <= c.requested; sim++) {
            const o = read(chamber, sim);
            if (o.exact !== null)
                values.push(o.exact);
            outcomes.push((o.exact ?? o.confirmed) >= t ? 1 : o.exact !== null ? 0 : -1);
        }
        states.push(outcomes);
        values.sort((a, b) => a - b);
        const n = values.length;
        return { chamber, seats, threshold: t, ...count(outcomes), exact: n,
            median: n ? (values[Math.floor((n - 1) / 2)] + values[Math.ceil((n - 1) / 2)]) / 2 : null };
    });
    return { ids, requested: c.requested, chambers, joint: states.length === 2 ? count(states[0].map((s, i) => s === 0 || states[1][i] === 0 ? 0 : s === 1 && states[1][i] === 1 ? 1 : -1)) : null };
}
function count(states: number[]): MajorityProbability { return { wins: states.filter(s => s === 1).length, losses: states.filter(s => s === 0).length, unknown: states.filter(s => s === -1).length }; }
export function majorityProbability(p: MajorityProbability, n: number) {
    return p.unknown === n ? 'n.d.' : `${p.unknown ? '≥ ' : ''}${(100 * p.wins / n).toLocaleString('it-IT', { maximumFractionDigits: 1 })}%`;
}
/** Generate only structurally admissible sets. Bounds ignore block weights and
 * thus overestimate achievable means; they can safely prune, never rank out a winner. */
export async function suggestMajorities(c: MajorityCatalogue, checkpoint: () => Promise<void> = async () => { }) {
    const units = [...c.units].sort((a, b) => a.id < b.id ? -1 : a.id > b.id ? 1 : 0);
    const coalitions = [...new Set(units.flatMap(u => u.coalition ? [u.coalition] : []))];
    const groups = coalitions.map(id => units.filter(u => u.coalition === id));
    const blocks = [...groups, ...units.filter(u => !u.coalition).map(u => [u])];
    const output: string[][] = [];
    let visited = 0;
    const score = (us: MajorityUnit[]) => c.chambers.reduce((sum, ch) => sum + us.reduce((n, u) => n + (u.means[ch] ?? 0), 0), 0);
    for (let size = 1; size <= units.length && output.length < 20; size++) {
        const best = new Map<string, {
            ids: string[];
            score: number;
        }>();
        const remaining = 20 - output.length;
        const ranked = () => [...best.values()].sort((a, b) => b.score - a.score || (a.ids.join('\0') < b.ids.join('\0') ? -1 : a.ids.join('\0') > b.ids.join('\0') ? 1 : 0));
        const add = (chosen: MajorityUnit[]) => {
            if (chosen.some(u => c.chambers.some(ch => u.means[ch] === undefined)))
                return;
            if (!c.chambers.every(ch => chosen.reduce((n, u) => n + u.means[ch]!, 0) >= threshold(c.seats[ch]!)))
                return;
            const ids = chosen.map(u => u.id).sort(), key = JSON.stringify(ids);
            best.set(key, { ids, score: score(chosen) });
            if (best.size > remaining)
                best.delete(JSON.stringify(ranked().at(-1)!.ids));
        };
        const walk = async (available: MajorityUnit[][], at: number, chosen: MajorityUnit[]) => {
            if (++visited % 256 === 0)
                await checkpoint();
            if (chosen.length === size) {
                add(chosen);
                return;
            }
            const left = size - chosen.length, rest = available.slice(at).flat();
            if (rest.length < left)
                return;
            const upper = (ch: Chamber) => chosen.reduce((n, u) => n + (u.means[ch] ?? 0), 0) + rest.map(u => u.means[ch] ?? 0).sort((a, b) => b - a).slice(0, left).reduce((a, b) => a + b, 0);
            if (c.chambers.some(ch => upper(ch) < threshold(c.seats[ch]!)))
                return;
            if (best.size === remaining && c.chambers.reduce((n, ch) => n + upper(ch), 0) < ranked().at(-1)!.score)
                return;
            for (let i = at; i < available.length; i++)
                if (available[i].length <= left)
                    await walk(available, i + 1, [...chosen, ...available[i]]);
        };
        if (size === 1)
            units.filter(u => u.kind === 'list').forEach(u => add([u]));
        else {
            for (const group of groups)
                await walk(group.map(u => [u]), 0, []);
            if (size === 2)
                await walk(units.filter(u => u.kind === 'list' && !u.coalition).map(u => [u]), 0, []);
            else
                await walk(blocks, 0, []);
        }
        output.push(...ranked().map(r => r.ids));
        await checkpoint();
    }
    return output;
}
