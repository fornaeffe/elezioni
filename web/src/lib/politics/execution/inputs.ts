import type { SourcePoll } from '../reform-2026/vote-share/source-types';
/** Normalize authored units/identities once, before either statistical model. */
import { chambers, type PoliticsScenario } from '../scenario/schema';
import { activeGenerator } from '../scenario/registry';
import { effectiveFilings, effectiveMembers } from '../scenario/effective';
import type { FastComponent, FastList, FastReference } from '../reform-2026/vote-share/forecast-types';
import type { M01SourceSettings } from '../generation/m01-compiler';
import type { M02Settings } from '../generation/m02';
import type { ExecutionData } from './assets';
import type { SourceSelection } from '../reform-2026/vote-share/source-compiler';
import { pollChoiceId } from '../reform-2026/vote-share/correspondences';

export function commonVoteInputs(s: PoliticsScenario, data: ExecutionData, chamberProfileId: string,
  coverage: M01SourceSettings['coverage']) {
  const model = activeGenerator(s), law = s.selection.scrutiny.id;
  const pools = s.history.pooling.filter(p => p.members.length >= 2);
  const componentMap = Object.fromEntries(pools.flatMap(p => p.members.map(id => [id, p.id])));
  const inactivePools = s.history.pooling.filter(p => p.members.length < 2);
  const inactivePoolIds = new Set(inactivePools.map(p => p.id));
  const singleMemberPoolAliases = new Map(inactivePools.filter(p => p.members.length === 1).map(p => [p.id, p.members[0]]));
  // An incomplete pool has no distinct model identity; a one-member declaration aliases its sole original component.
  const modelComponentId = (id: string) => singleMemberPoolAliases.get(id) ?? (inactivePoolIds.has(id) ? undefined : id);
  const modelComponentIds = (ids: Iterable<string>) => [...ids].flatMap(id => {
    const projected = modelComponentId(id);
    return projected ? [projected] : [];
  });
  const used = new Set(s.memberships.flatMap(m => chambers.flatMap(ch => modelComponentIds(effectiveMembers(s, m.listId, ch)))));
  // A future poll may introduce an identity absent from every historical
  // election. It cannot become a fitted component before that poll is eligible.
  const sourceMemberships = Object.fromEntries(s.history.sourceMemberships.map(row =>
    [row.choiceId, { members: [...row.members] }]));
  const datedPollMembers = new Set([...data.source.payload.polls, ...s.history.polls.added]
    .filter(p => s.history.polls.selected.includes(p.id) && !Object.hasOwn(s.history.polls.excluded, p.id) &&
      p.availableDate <= s.referenceDate && p.fieldworkEnd <= s.referenceDate)
    .flatMap(p => p.normalized.flatMap(a => sourceMemberships[pollChoiceId(p.id, a.label)]?.members ?? [])));
  const electionMembers = new Set(data.source.payload.choices.flatMap(c => sourceMemberships[c.id]?.members ?? []));
  const originalIds = s.subjects.components.map(c => c.id).filter(id => !Object.hasOwn(componentMap, id) &&
    (electionMembers.has(id) || datedPollMembers.has(id)));
  const components: FastComponent[] = [...new Set([...originalIds, ...pools.map(p => p.id), ...used])].sort().map(id => {
    const n = s.newComponents.find(n => n.id === id);
    return n ? { id, kind: 'new', provenance: n.provenance, fallback: {
      geographicLogProfile: n.fallback.M02.geographicLogProfile, profileSd: n.fallback.M02.profileSd,
      localInnovationSd: n.fallback.M02.localInnovationSd, nationalInnovationSd: n.fallback.M02.nationalInnovationSd } } : { id, kind: 'fitted', provenance: 'Scenario historical component basis' };
  });
  // An unused owned fallback is retained in the draft, never introduced into the fitted basis.
  const lists = (ch: 'camera' | 'senato'): FastList[] => s.subjects.lists.map(l => {
    const multiplier = s.modelSettings.M02.uncertaintyMultipliers.find(r => r.listId === l.id && r.chamber === ch);
    return { id: l.id, name: l.name, kind: l.kind, coalitionId: l.coalitionId,
      protectedMinority: l.minority ? { regionId: l.minority.regionId, legalReference: l.minority.legalReference ?? 'Rosatellum minority declaration' } : null,
      componentIds: modelComponentIds(effectiveMembers(s, l.id, ch)),
      ...(model.id !== 'M02' ? {} : { nationalUncertaintyMultiplier: multiplier?.national ?? 1, localUncertaintyMultiplier: multiplier?.local ?? 1 }) };
  });
  const scope = (r: PoliticsScenario['references'][number] | PoliticsScenario['nonValidReferences'][number]) =>
    r.scope.kind === 'national' ? { kind: 'national' as const } : { kind: r.scope.kind, code: r.scope.code };
  const references: FastReference[] = s.references.filter(r => r.appliesTo.includes(model.id) &&
    !(r.subject.kind === 'component' && modelComponentId(r.subject.id) === undefined)).map(r => ({ id: r.id,
    scope: scope(r), channel: r.channel, subject: { ...r.subject,
      ...(r.subject.kind === 'component' ? { id: modelComponentId(r.subject.id)! } : {}) }, mean: r.mean,
    // M01 never consumes the SD; absence does not acquire a numerical meaning in the draft.
    sdPercentagePoints: r.uncertainty?.sdPercentagePoints ?? 0 }));
  const generation = { model: model.id, modelVersion: model.version,
    compositions: model.id === 'M01' ? m01Compositions(s) : {},
    supplementalPolls: model.id === 'M01' ? s.modelSettings.M01.supplementalPolls.map(p => ({ ...p, groups: p.groups.map(g => ({ ...g, members: [...g.members] })) })) : [] };
  const common: M01SourceSettings = { generation, referenceDate: s.referenceDate, electionDate: s.electionDate,
    ...(model.id === 'M01' ? { parameterDate: s.modelSettings.M01.parameterDate } : {}),
    components, componentMap, sourceMemberships, lists: { camera: lists('camera'), senato: lists('senato') }, coverage,
    polls: { selected: s.history.polls.selected.filter(id => !Object.hasOwn(s.history.polls.excluded, id)),
      added: structuredClone(s.history.polls.added) as SourcePoll[],
      excluded: { ...s.history.polls.excluded } },
    references, nonValidReferences: s.nonValidReferences.filter(r => r.appliesTo.includes(model.id)).map(r => ({
      id: r.id, scope: scope(r), channel: r.channel, mean: r.mean, sdPercentagePoints: r.uncertainty?.sdPercentagePoints ?? 0 })),
    renewal: s.renewal, seed: s.execution.simulationSeed, chamberProfileId };
  const m02 = s.modelSettings.M02;
  const fast: M02Settings = { generation, seed: common.seed, electionDate: common.electionDate, renewal: common.renewal,
    coverage, chamberProfileId, referenceDate: common.referenceDate, fitSeed: s.execution.fittingSeed,
    lists: common.lists, components, references, nonValidReferences: common.nonValidReferences,
    models: { statistical: m02.statistical, ...m02.policies, forecast: m02.forecast, forecastScale: m02.forecastScale,
      profileRegionCorrelation: m02.profileRegionCorrelation, forecastReference: m02.forecastReference },
    data: { sourceBundleId: data.source.id, fittedStateId: '', profileStateId: '', geographyVersion: data.geography.version } };
  const selection: SourceSelection = { referenceDate: s.referenceDate, electionIds: [...s.history.electionIds],
    pollIds: common.polls.selected, components: components.filter(c => c.kind === 'fitted').map(c => c.id),
    sourceMemberships, componentMap, targets: data.electorates.map(e => ({ code: e.code, electors: e.camera })), targetContext: 'camera' };
  return { common, fast, selection, filings: (listId: string) => effectiveFilings(s, law, listId) };
}

export function m01Compositions(s: PoliticsScenario) {
  return Object.fromEntries(s.history.sourceMemberships.flatMap(row => row.m01Fractions === undefined ? [] :
    [[row.choiceId, { fractions: { ...row.m01Fractions },
      ...(Object.keys(row.m01Fractions).some(id => !row.members.includes(id)) ? { proxy: true } : {}) }]]));
}
