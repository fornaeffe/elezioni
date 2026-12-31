import type { Chamber } from './scenario/schema';
import type { PoliticalSeatUnit } from './seat-units';
type MajorityUnitIdentity = { -readonly [K in keyof PoliticalSeatUnit]: PoliticalSeatUnit[K] };
export interface MajorityUnit extends MajorityUnitIdentity {
    means: Partial<Record<Chamber, number>>;
    observations?: Partial<Record<Chamber, SeatObservation>>;
    minimum: boolean;
}
export interface MajorityCatalogue {
    units: MajorityUnit[];
    chambers: Chamber[];
    requested: number;
    /** Original simulation ID; requested retains the archive's denominator. */
    simulation?: number;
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
    observation?: SeatObservation;
}
export interface MajorityResult {
    ids: string[];
    /** Number of evaluated samples: archive requested count, or one when filtered. */
    requested: number;
    simulation?: number;
    chambers: MajorityChamber[];
    joint: MajorityProbability | null;
}
export const majoritySampleCount = (c: MajorityCatalogue) => c.simulation === undefined ? c.requested : 1;
export function majorityOutcome(p: MajorityProbability) {
    return p.wins ? 'sì' : p.losses ? 'no' : 'non determinabile';
}
/** Values for presentation and search ordering; never store exact counts as means. */
export function majorityUnitValue(c: MajorityCatalogue, u: MajorityUnit, chamber: Chamber) {
    if (c.simulation === undefined) return { value: u.means[chamber] ?? null, minimum: u.minimum };
    const o = u.observations?.[chamber];
    return { value: o ? o.exact ?? (o.confirmed > 0 ? o.confirmed : null) : null, minimum: o?.exact == null };
}
export const threshold = (seats: number) => Math.floor(seats / 2) + 1;
export type MajorityState = -1 | 0 | 1;
export function majorityState(o: SeatObservation, t: number): MajorityState {
    return (o.exact ?? o.confirmed) >= t ? 1 : o.exact !== null ? 0 : -1;
}
export function jointMajorityState(states: MajorityState[]): MajorityState {
    return states.includes(0) ? 0 : states.every(s => s === 1) ? 1 : -1;
}
/** Same outcome contract as the detailed aggregation, without sorting medians. */
export function evaluateMajority(c: MajorityCatalogue, read: (ch: Chamber, simulation: number) => SeatObservation): MajorityProbability {
    const result = { wins: 0, losses: 0, unknown: 0 };
    for (let sim = 1; sim <= majoritySampleCount(c); sim++) {
        const state = jointMajorityState(c.chambers.map(ch => majorityState(read(ch, sim), threshold(c.seats[ch]!))));
        if (state === 1) result.wins++;
        else if (state === 0) result.losses++;
        else result.unknown++;
    }
    return result;
}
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
    const states: MajorityState[][] = [];
    const chambers = c.chambers.map(chamber => {
        const seats = c.seats[chamber]!;
        const t = threshold(seats);
        const values: number[] = [], outcomes: MajorityState[] = [];
        for (let sim = 1; sim <= majoritySampleCount(c); sim++) {
            const o = read(chamber, sim);
            if (o.exact !== null)
                values.push(o.exact);
            outcomes.push(majorityState(o, t));
        }
        states.push(outcomes);
        values.sort((a, b) => a - b);
        const n = values.length;
        return { chamber, seats, threshold: t, ...count(outcomes), exact: n,
            ...(c.simulation === undefined ? {} : { observation: read(chamber, 1) }),
            median: n ? (values[Math.floor((n - 1) / 2)] + values[Math.ceil((n - 1) / 2)]) / 2 : null };
    });
    return { ids, requested: majoritySampleCount(c), ...(c.simulation === undefined ? {} : { simulation: c.simulation }), chambers, joint: states.length === 2 ? count(states[0].map((s, i) => jointMajorityState([s, states[1][i]]))) : null };
}
function count(states: number[]): MajorityProbability { return { wins: states.filter(s => s === 1).length, losses: states.filter(s => s === 0).length, unknown: states.filter(s => s === -1).length }; }
export function majorityProbability(p: MajorityProbability, n: number) {
    return p.unknown === n ? 'n.d.' : `${p.unknown ? '≥ ' : ''}${(100 * p.wins / n).toLocaleString('it-IT', { maximumFractionDigits: 1 })}%`;
}
