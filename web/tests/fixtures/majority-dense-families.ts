/** Presentation-only fixture: two roots and 2,000 equally sized shared
 * reinforcements. Tests DOM bounds independently of election fitting/search. */
import { aggregateMajorityTotals, threshold, type MajorityCatalogue } from '../../src/lib/politics/majority';
import type { MajorityProposal } from '../../src/lib/politics/majority-search';

export function denseMajorityFamilies(catalogue: MajorityCatalogue): MajorityProposal[] {
    const outcome = (wins: number) => ({ wins, losses: catalogue.requested - wins, unknown: 0 });
    const template = (wins: number) => aggregateMajorityTotals(catalogue, [], (ch, sim) => ({
        confirmed: 0, exact: threshold(catalogue.seats[ch]!) - Number(sim > wins),
    }));
    const root = template(500), extension = template(950);
    const roots = catalogue.units.slice(0, 2).map(u => u.id), tail = catalogue.units.slice(2).map(u => u.id);
    const proposals: MajorityProposal[] = roots.map(id => ({ result: { ...root, ids: [id] }, levels: [0.5], splitCoalitions: [], removals: [{ ids: [id], probability: outcome(0) }] }));
    const walk = (at: number, ids: string[]) => {
        if (proposals.length === 2002) return;
        if (ids.length === 7) {
            const selected = [...roots, ...ids].sort();
            proposals.push({ result: { ...extension, ids: selected }, levels: [0.95], splitCoalitions: [],
                removals: selected.map(id => ({ ids: [id], probability: outcome(800) })) });
            return;
        }
        for (let i = at; i < tail.length; i++) walk(i + 1, [...ids, tail[i]]);
    };
    walk(0, []);
    return proposals;
}
