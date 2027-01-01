import type { Chamber, ReformScrutinyInput } from './input';
import { inputShape } from './shape';
import type { ValidationIssue } from './shape';
import { ChamberContext, key, validateEndowments, validatePoliticalLinks, ValidationContext } from './validation-context';
import { validateCandidatures, type CandidateUse } from './candidature-validation';
import { validateVotes } from './vote-validation';

declare const validated: unique symbol;
export type ValidatedReformScrutinyInput = ReformScrutinyInput & { readonly [validated]: true };
export type ReformInputValidation =
  | { readonly valid: true; readonly input: ValidatedReformScrutinyInput; readonly issues: readonly [] }
  | { readonly valid: false; readonly issues: readonly ValidationIssue[] };

// Certificates are local identities, never a serializable flag or a type cast.
// Only our recursively frozen copies qualify. Object.isFrozen alone would let
// a shallow-frozen caller retain mutable nested votes/candidatures.
const certified = new WeakSet<object>();
const owned = new WeakSet<object>();
const invariants = new WeakMap<ReformScrutinyInput['candidates'], ValidatedReformScrutinyInput>();
const chamberVotes = new Set(['ordinaryVotes', 'specialVotes', 'ordinarySlates']);
const preferences = new Set(['preferences']);
const renewalField = new Set(['renewal']);
function sameFields<T extends object>(a: T, b: T, excluded: ReadonlySet<string>) {
  const keys = Object.keys(a) as (keyof T)[];
  return keys.length === Object.keys(b).length && keys.every(k => excluded.has(String(k)) || a[k] === b[k]);
}
function sameInvariants(a: ReformScrutinyInput, b: ReformScrutinyInput): boolean {
  if (!sameFields(a, b, renewalField) || a.renewal.kind !== b.renewal.kind) return false;
  const chambers = (input: ReformScrutinyInput) => input.renewal.kind === 'joint'
    ? [input.renewal.camera, input.renewal.senato] : [input.renewal.chamber];
  const previous = chambers(b);
  return chambers(a).every((c, i) => sameFields(c, previous[i], chamberVotes) &&
    c.ordinarySlates.length === previous[i].ordinarySlates.length && c.ordinarySlates.every((s, j) =>
      sameFields(s, previous[i].ordinarySlates[j], preferences)));
}
function immutableCopy<T>(value: T, copies = new WeakMap<object, object>()): T {
  if (value === null || typeof value !== 'object' || owned.has(value)) return value;
  const prior = copies.get(value);
  if (prior) return prior as T;
  const copy = Array.isArray(value) ? [] : Object.create(Object.getPrototypeOf(value));
  copies.set(value, copy);
  for (const [key, child] of Object.entries(value)) {
    const item = immutableCopy(child, copies);
    if (key === '__proto__') Object.defineProperty(copy, key, { value: item, enumerable: true, writable: true, configurable: true });
    else copy[key] = item;
  }
  Object.freeze(copy); owned.add(copy);
  return copy as T;
}

/** Strict, non-coercing boundary. Never migrates legacy snapshots or attributes votes. */
export function validateReformScrutinyInput(value: unknown): ReformInputValidation {
  if (value !== null && typeof value === 'object' && certified.has(value))
    return { valid: true, input: value as ValidatedReformScrutinyInput, issues: [] };
  const issues: ValidationIssue[] = [];
  if (!inputShape.check(value, '$', issues)) return { valid: false, issues };
  const input = value as ReformScrutinyInput;
  const v = new ValidationContext(input);
  const renewal = input.renewal;
  if (renewal.kind === 'joint' && (renewal.camera.chamber !== 'camera' || renewal.senato.chamber !== 'senato')) {
    v.add('INCOMPATIBLE_RENEWAL', '$.renewal', 'Joint renewal requires the correctly identified Camera and Senato inputs.');
  }
  const chambers = (renewal.kind === 'joint' ? [renewal.camera, renewal.senato] : [renewal.chamber]).map(d => new ChamberContext(v, d));
  const prior = invariants.get(input.candidates);
  if (!prior || !sameInvariants(input, prior)) validateFullInput(v, chambers);
  // Counts, composition, electorate capacity and preference certificates are
  // checked for EVERY counterfactual, even when immutable candidatures match.
  else for (const chamber of chambers) validateVotes(chamber);
  if (v.issues.length) return { valid: false, issues: v.issues };
  // Keep the public boundary strict and detached. Path-copied counterfactuals
  // may share only our immutable subtrees; all new data is still fully checked.
  // Worker/JSON clones lose the certificate and must pass validation again.
  const frozen = immutableCopy(input) as ValidatedReformScrutinyInput;
  certified.add(frozen); invariants.set(frozen.candidates, frozen);
  return { valid: true, input: frozen, issues: [] };
}

/** Only immutable identity matches can reuse this proof. Compare every field
 * except votes/preferences; new schema fields conservatively invalidate reuse. */
function validateFullInput(v: ValidationContext, chambers: readonly ChamberContext[]): void {
  const input = v.input;
  const uses = new Map<string, CandidateUse[]>();
  for (const chamber of chambers) {
    validatePoliticalLinks(chamber);
    validateEndowments(chamber);
    for (const [id, placements] of validateCandidatures(chamber)) uses.set(id, [...(uses.get(id) ?? []), ...placements]);
    validateVotes(chamber);
  }
  for (const person of input.candidates) {
    const placements = uses.get(person.id) ?? [];
    const path = `$.candidates.${person.id}`;
    const activeChambers = new Set(placements.map(x => x.chamber));
    // C19(5)-(6): «nella circoscrizione Estero» / «contemporaneamente».
    if (activeChambers.size > 1) v.add('INVALID_CANDIDATURE', path, 'The same person cannot contest both chambers.', 'C19(6)');
    v.index(person.externalCandidacies, x => key(x.chamber, x.kind), `${path}.externalCandidacies`);
    for (const declaration of person.externalCandidacies) {
      if (placements.some(x => x.chamber !== declaration.chamber)) v.add('INVALID_CANDIDATURE', path, 'External declaration conflicts with a candidature in the other chamber.', 'C19(6)');
      if (declaration.kind === 'domestic' && activeChambers.has(declaration.chamber)) v.add('INVALID_CANDIDATURE', path, 'All domestic candidatures in a renewed chamber must be included in its slates.');
      if (declaration.kind === 'foreign' && placements.some(x => x.chamber === declaration.chamber && x.role !== 'special-uninominal')) v.add('INVALID_CANDIDATURE', path, 'Foreign and ordinary/bonus candidatures are incompatible.', 'C19(5); S9');
    }
  }
  validateBonusLinks(v, chambers);
  validateModelMetadata(v, chambers);
}

function validateBonusLinks(v: ValidationContext, chambers: readonly ChamberContext[]): void {
  const links = v.input.bonusLinks;
  if (v.input.renewal.kind === 'single' && links.length) v.add('INCOMPATIBLE_RENEWAL', '$.bonusLinks', 'Single-chamber renewal cannot declare joint bonus links.', 'C18-bis(2-ter)/S9(2-bis)');
  for (const side of ['camera', 'senato'] as const) {
    v.index(links, x => key(x[side].kind, x[side].id), `$.bonusLinks.${side}`);
    for (const link of links) {
      chambers.find(x => x.data.chamber === side)?.subject(link[side], `$.bonusLinks.${side}`);
      if (!link.cameraDeclares || !link.senatoDeclares) v.add('INVALID_LINK', '$.bonusLinks', 'Cross-chamber bonus links must be explicitly reciprocal.', 'C14-bis(3-bis)/S8(1-bis)');
    }
  }
}

function validateModelMetadata(v: ValidationContext, chambers: readonly ChamberContext[]): void {
  const model = v.input.chamberModel;
  if (model.kind === 'supplied') return;
  const p = '$.chamberModel.references';
  const seen = new Set<string>();
  model.references.forEach((row, index) => {
    const path = `${p}[${index}]`;
    if (row.listIds.camera === null && row.listIds.senato === null) v.add('INVALID_METADATA', path, 'A resolved reference must identify at least one chamber list.');
    for (const side of ['camera', 'senato'] as const satisfies readonly Chamber[]) {
      const id = row.listIds[side];
      const resolved = row[side];
      if ((id === null) !== (resolved === null)) v.add('INVALID_METADATA', path, 'List identity and resolved chamber reference must be present together.');
      if (id !== null) {
        const context = chambers.find(c => c.data.chamber === side);
        if (!context) v.add('INVALID_METADATA', path, 'References must concern a renewed chamber.');
        else v.reference(context.lists, id, path);
        const identity = key(side, id, row.scope.kind, row.scope.kind === 'national' ? '' : row.scope.code);
        if (seen.has(identity)) v.add('INVALID_METADATA', path, 'Duplicate resolved reference for a chamber list and scope.');
        seen.add(identity);
      }
    }
  });
}
