import { effectiveFilings, effectiveMembers, renewed } from '../scenario/effective';
import { activeGenerator } from '../scenario/registry';
import { chambers, type Chamber, type PoliticsScenario, type Reference } from '../scenario/schema';
import { effectiveUncertaintyMultipliers } from '../scenario/references';

type Channel = Reference['channel'];

export function editorComponents(scenario: PoliticsScenario) {
  const law = scenario.selection.scrutiny.id;
  const model = activeGenerator(scenario).id;
  const activeChambers = chambers.filter(chamber => renewed(scenario, chamber));
  const movement = scenario.electionDate > scenario.referenceDate && scenario.modelSettings.M02.forecastScale > 0;
  const automatic = new Map(scenario.newComponents.map(component => [component.id, component]));
  const names = new Map(scenario.subjects.components.map(component => [component.id, component.name]));
  const usage = new Map<string, { chamber: Chamber; listId: string; soleMember: boolean }[]>();

  for (const list of scenario.subjects.lists) {
    const filedChambers = new Set(effectiveFilings(scenario, law, list.id).map(filing => filing.chamber));
    for (const chamber of filedChambers) {
      const members = effectiveMembers(scenario, list.id, chamber);
      for (const id of members) {
        const uses = usage.get(id) ?? [];
        uses.push({ chamber, listId: list.id, soleMember: members.length === 1 });
        usage.set(id, uses);
      }
    }
  }

  return [...usage].map(([id, uses]) => {
    const component = automatic.get(id);
    const soleUses = uses.filter(use => use.soleMember);
    // M02 applies automatic-component references to support before conditioning on filings.
    const referenceChambers = model === 'M02' ? (component ? activeChambers : []) :
      activeChambers.filter(chamber => soleUses.some(use => use.chamber === chamber));
    // M01 translates a common component reference into a common reference for
    // each matching list, so each match must hold in every renewed chamber.
    const common = referenceChambers.length === activeChambers.length && (model === 'M02' ||
      soleUses.every(use => activeChambers.every(chamber =>
        soleUses.some(other => other.listId === use.listId && other.chamber === chamber))));
    const referenceChannels: Channel[] = common ? ['common', ...referenceChambers] : referenceChambers;
    const multipliers = component ? uses.map(({ listId, chamber }) =>
      effectiveUncertaintyMultipliers(scenario, listId, chamber)) : [];
    return {
      id, name: component?.name ?? names.get(id) ?? id, component, referenceChannels,
      profileUncertainty: multipliers.some(values => values.local > 0),
      localInnovation: movement && multipliers.some(values => values.local > 0),
      nationalInnovation: movement && multipliers.some(values => values.national > 0)
    };
  }).sort((a, b) => a.name.localeCompare(b.name, 'it') || a.id.localeCompare(b.id));
}
