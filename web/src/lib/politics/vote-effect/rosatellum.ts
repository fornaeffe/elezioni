import { ROSATELLUM } from '../scenario/schema';
import { OTHER_LIST_ID, OTHER_LIST_NAME } from '../../core/other-list';
import { legacyPluriCandidateKey, legacyUniCandidateKey } from '../ballot-identity';
import { sumVoteCounts } from '../reform-2026/figures';
import type { CandidatoUniInputRow, ListeUniRow } from '../types';
import { requireCount, voteEffectError } from './contract';
import type { VoteEffectLawAdapter, VoteEffectOwnedSeat } from './adapter';

const canonicalList = (id: string) => id === OTHER_LIST_NAME ? OTHER_LIST_ID : id;

function supportingLists(candidate: CandidatoUniInputRow, lists: readonly ListeUniRow[]): string[] {
  const support = lists.filter(l => legacyUniCandidateKey(l) === legacyUniCandidateKey(candidate));
  const ids = [...new Set(support.map(l => canonicalList(l.LISTA)))];
  if (!ids.length) voteEffectError('INVALID_INPUT', 'Uninominal candidate has no supporting lists');
  return ids;
}

export const rosatellumVoteEffectAdapter: VoteEffectLawAdapter<typeof ROSATELLUM> = {
  readBallots(request, selection, electorates) {
    return selection.destinations.flatMap(d => {
      const chamber = request.chambers.find(c => c.context.ramo === d.location.chamber);
      if (!chamber) voteEffectError('INVALID_INPUT', 'Perturbed chamber is absent from the legal input');
      return d.physical.map(p => {
        const electorate = electorates?.get(p.collegeId);
        if (!electorate) voteEffectError('MISSING_ELECTORATE', `Missing exact physical electorate ${p.collegeId}`);
        const lists = chamber.input.liste_uni.filter(l => String(l.COLLEGIOUNINOMINALE) === p.inputCode);
        const candidates = chamber.input.candidati_uni.filter(c => String(c.COLLEGIOUNINOMINALE) === p.inputCode);
        if (!lists.length || !candidates.length) voteEffectError('INVALID_INPUT', 'Selected physical ballot is missing');
        if (lists.some(l => l.CANDIDATO !== null && candidates.filter(c => legacyUniCandidateKey(c) === legacyUniCandidateKey(l)).length !== 1))
          voteEffectError('INVALID_INPUT', 'Every linked list ballot must identify a unique local candidate');
        for (const candidate of candidates) {
          const direct = sumVoteCounts(lists.filter(l => legacyUniCandidateKey(l) === legacyUniCandidateKey(candidate)).map(l => l.VOTI_LISTA));
          if (candidate.VOTI_CANDIDATO < direct) voteEffectError('INVALID_INPUT', 'Candidate votes are below linked direct votes');
        }
        const residual = lists.filter(l => l.CANDIDATO === null);
        if (residual.some(l => canonicalList(l.LISTA) !== OTHER_LIST_ID))
          voteEffectError('INVALID_INPUT', 'Only candidate-free Other votes may lack a supporting candidate');
        return { chamber: chamber.context.ramo, collegeId: p.collegeId,
          electors: requireCount(electorate.electors, 'Physical electorate'),
          // Candidate-only ballots are already in these totals; linked direct
          // list counts must not be added again (DPR 361/1957 art. 77).
          validVotes: sumVoteCounts([...candidates.map(c => c.VOTI_CANDIDATO), ...residual.map(l => l.VOTI_LISTA)]) };
      });
    });
  },
  perturb(request, listId, additions) {
    const copy = structuredClone(request);
    for (const addition of additions) {
      const chamber = copy.chambers.find(c => c.context.ramo === addition.chamber);
      if (!chamber) voteEffectError('INVALID_INPUT', 'Missing perturbed chamber');
      const rows = chamber.input.liste_uni.filter(l => String(l.COLLEGIOUNINOMINALE) === addition.inputCode && canonicalList(l.LISTA) === listId);
      if (rows.length !== 1 || rows[0].CANDIDATO === null) voteEffectError('INVALID_INPUT', 'Target list has no unique linked ballot row');
      const row = rows[0];
      const candidates = chamber.input.candidati_uni.filter(c => legacyUniCandidateKey(c) === legacyUniCandidateKey(row));
      if (candidates.length !== 1) voteEffectError('INVALID_INPUT', 'Target list has no unique linked candidate');
      row.VOTI_LISTA = sumVoteCounts([row.VOTI_LISTA, addition.votes]);
      candidates[0].VOTI_CANDIDATO = sumVoteCounts([candidates[0].VOTI_CANDIDATO, addition.votes]);
    }
    return copy;
  },
  endowments(request) {
    return Object.fromEntries(request.chambers.map(c => [c.context.ramo, requireCount(c.context.totale_seggi, 'Domestic seat endowment', 1)]));
  },
  ledger(request, result, chamberId, capacity) {
    const source = request.chambers.find(c => c.context.ramo === chamberId);
    if (!source) voteEffectError('INVALID_INPUT', 'Result chamber differs from the renewed input');
    // The scenario's stable coalition/list identity is attached below through
    // the common internal ticket contract emitted by the law assembler.
    const owner = (candidate: CandidatoUniInputRow): string => {
      const units = supportingLists(candidate, source.input.liste_uni).map(id => {
        const metadata = source.context.liste_naz.find(l => canonicalList(l.LISTA) === id);
        if (!metadata) voteEffectError('INVALID_INPUT', 'Missing political metadata for uninominal support');
        const ticket = metadata.COALIZIONE;
        if (ticket?.startsWith('coalition:')) return `uninominal:${ticket.slice('coalition:'.length)}`;
        if (ticket === null || ticket === `list:${id}`) return `list:${id}`;
        voteEffectError('INVALID_INPUT', 'Unrecognized common-politics electoral ticket');
      });
      if (new Set(units).size !== 1) voteEffectError('INVALID_INPUT', 'Candidate has conflicting political support tickets');
      return units[0];
    };
    const possible: VoteEffectOwnedSeat[] = [
      ...source.input.candidati_pluri.map(c => ({ unitId: `list:${canonicalList(c.LISTA)}`, address: { kind: 'college' as const, code: String(c.COLLEGIOPLURINOMINALE) } })),
      ...source.input.candidati_uni.map(c => ({ unitId: owner(c), address: { kind: 'uninominal' as const, code: String(c.COLLEGIOUNINOMINALE) } })),
    ];
    const output = result?.chambers.find(c => c.chamber === chamberId)?.output;
    if (!output) return { possible, filled: [], unknownSeats: capacity };
    const uni = new Map(source.input.candidati_uni.map(c => [legacyUniCandidateKey(c), c]));
    const filled: VoteEffectOwnedSeat[] = [
      ...output.candidati_pluri.filter(c => c.ELETTO).map(c => ({ unitId: `list:${canonicalList(c.LISTA)}`,
        address: { kind: 'college' as const, code: String(c.COLLEGIOPLURINOMINALE) } })),
      ...output.candidati_uni.filter(c => c.ELETTO).map(c => {
        const candidate = uni.get(legacyUniCandidateKey(c));
        if (!candidate) voteEffectError('INVALID_INPUT', 'Elected uninominal candidature is missing from the base input');
        return { unitId: owner(candidate), address: { kind: 'uninominal' as const, code: String(c.COLLEGIOUNINOMINALE) } };
      }),
    ];
    const electedPeople = [...output.candidati_pluri, ...output.candidati_uni].filter(c => c.ELETTO).map(c => c.CANDIDATO);
    if (new Set(electedPeople).size !== electedPeople.length) voteEffectError('INVALID_SAMPLE', 'A person is counted as elected in multiple slots');
    const uniRows = new Set(output.candidati_uni.map(legacyUniCandidateKey));
    const pluriRows = new Set(output.candidati_pluri.map(legacyPluriCandidateKey));
    const complete = source.input.candidati_uni.every(c => uniRows.has(legacyUniCandidateKey(c))) &&
      source.input.candidati_pluri.every(c => pluriRows.has(legacyPluriCandidateKey(c)));
    // ELETTO_QUI_O_ALTROVE alone is not a local election. Seat quotas in
    // liste_pluri are not a substitute for final personal ELETTO outcomes.
    return { possible, filled, unknownSeats: complete ? 0 : requireCount(capacity - filled.length, 'Missing seat capacity') };
  },
};
