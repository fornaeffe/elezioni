import type { CandidateObservation, CandidateSlot, CandidateSlotOutcome, FixedCandidate } from './candidate-results';
import type { PoliticsSimulationRequest, PoliticsSimulationResult } from './simulation-scrutiny';
import { REFORM, type PoliticsScenario } from './scenario/schema';

/** Use the final location, never the original entitlement or preliminary winners.
 * Law-specific election/option/recovery rules remain in the scrutiny core. */
export function candidateObservations(candidates: readonly FixedCandidate[], scenario: PoliticsScenario,
  simulation: number, request?: PoliticsSimulationRequest, result?: PoliticsSimulationResult): CandidateObservation[] {
  if (!candidates.length) return [];
  const slots = new Map(candidates.map(c => [c.id, [] as CandidateSlotOutcome[]]));
  const add = (id: string, slot: CandidateSlot, outcome: 0 | 1 | null) => slots.get(id)?.push({ slot, outcome });
  if (request?.algorithmId === REFORM) {
    const chambers = request.input.renewal.kind === 'joint' ? [request.input.renewal.camera, request.input.renewal.senato] : [request.input.renewal.chamber];
    for (const ch of chambers) {
      const legal = result?.algorithmId === REFORM ? result.result : undefined;
      const execution = legal?.chambers.find(c => c.chamber === ch.chamber);
      const seats = legal?.seats.filter(s => s.entitlement.chamber === ch.chamber) ?? [];
      const complete = !!execution?.recovery && execution.recovery.status !== 'non-computable' && seats.every(s => s.status !== 'unresolved');
      const outcome = (id: string, slot: CandidateSlot): 0 | 1 | null => {
        const winner = seats.some(s => s.status === 'filled' && s.candidateId === id &&
          (slot.role === 'bonus' ? s.electedAt.collegeId === null && s.electedAt.territoryId === slot.location &&
            s.electedAt.subject.kind === slot.owner.kind && s.electedAt.subject.id === slot.owner.id :
            s.electedAt.collegeId === slot.location &&
            (slot.role === 'special' ? s.category === 'special-uninominal' : s.category !== 'special-uninominal' && s.electedAt.listId === slot.owner.id)));
        return winner ? 1 : complete ? 0 : null;
      };
      for (const slate of ch.ordinarySlates) slate.candidateIds.forEach((id, i) => {
        if (!slots.has(id)) return;
        const slot: CandidateSlot = { chamber: ch.chamber, role: 'ordinary', location: slate.collegeId, locationName: slate.collegeId,
          owner: { kind: 'list', id: slate.listId }, position: i + 1, affiliationListId: slate.listId };
        add(id, slot, outcome(id, slot));
      });
      for (const slate of ch.bonusSlates) slate.candidates.forEach((c, i) => {
        if (!slots.has(c.candidateId)) return;
        const slot: CandidateSlot = { chamber: ch.chamber, role: 'bonus', location: slate.territoryId, locationName: slate.territoryId,
          owner: slate.subject, position: i + 1, affiliationListId: c.affiliationListId };
        add(c.candidateId, slot, outcome(c.candidateId, slot));
      });
      for (const c of ch.specialCandidatures) {
        if (!slots.has(c.candidateId)) continue;
        const list = ch.lists.find(l => l.id === c.linkedListIds[0]);
        if (!list) throw new Error('Special candidate has no supporting list');
        const slot: CandidateSlot = { chamber: ch.chamber, role: 'special', location: c.collegeId, locationName: c.collegeId,
          owner: list.coalitionId === null ? { kind: 'list', id: list.id } : { kind: 'coalition', id: list.coalitionId },
          position: 1, affiliationListId: c.affiliationListId };
        add(c.candidateId, slot, outcome(c.candidateId, slot));
      }
    }
  } else if (request) {
    for (const ch of request.chambers) {
      const output = result && result.algorithmId !== REFORM ? result.chambers.find(c => c.chamber === ch.context.ramo)?.output : undefined;
      for (const c of ch.input.candidati_pluri) {
        if (!slots.has(c.CANDIDATO)) continue;
        const elected = output?.candidati_pluri.find(r => r.CANDIDATO === c.CANDIDATO && r.LISTA === c.LISTA &&
          String(r.COLLEGIOPLURINOMINALE) === String(c.COLLEGIOPLURINOMINALE) && r.NUMERO === c.NUMERO);
        add(c.CANDIDATO, { chamber: ch.context.ramo, role: 'plurinominal', location: String(c.COLLEGIOPLURINOMINALE),
          locationName: String(c.COLLEGIOPLURINOMINALE), owner: { kind: 'list', id: c.LISTA }, position: c.NUMERO,
          affiliationListId: c.LISTA }, elected ? (elected.ELETTO ? 1 : 0) : null);
      }
      for (const c of ch.input.candidati_uni) {
        if (!slots.has(c.CANDIDATO)) continue;
        const support = ch.input.liste_uni.find(l => l.CANDIDATO === c.CANDIDATO &&
          String(l.COLLEGIOUNINOMINALE) === String(c.COLLEGIOUNINOMINALE));
        const list = scenario.subjects.lists.find(l => l.id === support?.LISTA);
        if (!list) throw new Error('Uninominal candidate has no supporting list');
        const elected = output?.candidati_uni.find(r => r.CANDIDATO === c.CANDIDATO && String(r.COLLEGIOUNINOMINALE) === String(c.COLLEGIOUNINOMINALE));
        add(c.CANDIDATO, { chamber: ch.context.ramo, role: 'uninominal', location: String(c.COLLEGIOUNINOMINALE),
          locationName: String(c.COLLEGIOUNINOMINALE), owner: list.coalitionId === null ? { kind: 'list', id: list.id } : { kind: 'coalition', id: list.coalitionId },
          position: 1, affiliationListId: null }, elected ? (elected.ELETTO ? 1 : 0) : null);
      }
    }
  }
  return candidates.map(c => {
    const filed = request ? slots.get(c.id)! : null;
    const elected = result?.algorithmId === REFORM ? result.result.seats.some(s => s.status === 'filled' && s.candidateId === c.id) :
      result?.chambers.some(ch => [...ch.output.candidati_uni, ...ch.output.candidati_pluri].some(r => r.CANDIDATO === c.id && r.ELETTO));
    return { simulation, candidate: c.id, slots: filed,
      outcome: elected || filed?.some(s => s.outcome === 1) ? 1 : filed?.length && filed.every(s => s.outcome === 0) ? 0 : null };
  });
}
