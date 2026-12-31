import { REFORM, type LawId, type PoliticsScenario } from './scenario/schema';

export interface PoliticalSeatUnit {
  readonly id: string;
  readonly name: string;
  readonly kind: 'list' | 'uninominal' | 'unaffiliated';
  readonly coalition: string | null;
}

/** Disjoint political ownership used by majority composition and vote effects.
 * Rosatellum coalition uni seats are never distributed among member lists. */
export function politicalSeatUnits(s: PoliticsScenario, law: LawId, includeUnaffiliated: boolean): PoliticalSeatUnit[] {
  const units: PoliticalSeatUnit[] = s.subjects.lists.map(l => ({ id: `list:${l.id}`, name: l.name,
    kind: 'list', coalition: l.coalitionId }));
  if (law === REFORM) {
    if (includeUnaffiliated) units.push({ id: 'unaffiliated', name: 'Senza affiliazione dichiarata', kind: 'unaffiliated', coalition: null });
  } else {
    for (const co of s.subjects.coalitions) units.push({ id: `uninominal:${co.id}`,
      name: `Uninominali sostenuti da ${co.name}`, kind: 'uninominal', coalition: co.id });
  }
  return units;
}
