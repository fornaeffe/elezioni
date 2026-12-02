import { array, count, literal, object, optional, text, union, type Infer } from './json-shape';

export const diagnosticDetailsShape = union(
  object({ kind: literal('I07_CROSS_REGION_RECOVERY'), origin: text, destination: text,
    route: text, outcome: literal('filled', 'unfilled', 'unresolved') }),
  object({ kind: literal('I03_DRAW'), stage: text, chosen: text }),
  object({ kind: literal('I13_INTEGER_SEAT_REMOVAL', 'I16_REUSED_RECIPIENT_REMAINDER'),
    area: text, target: text, before: count, after: count, pass: optional(count) }),
  object({ kind: literal('I14_REPEATED_REMAINDER_PASS'), area: text, pass: count, remaining: count, targets: array(text) }),
  object({ kind: literal('I15_DISJOINED_GROUP_CORRECTION'), capacity: count, entitlement: count }),
  object({ kind: literal('I17_ZERO_VOTE_CORRECTION_RECIPIENT'), recipients: array(text) }),
  object({ kind: literal('R26_SEAT_SOURCE'), method: literal('census', 'decree'), censusDate: optional(text) }),
  object({ kind: literal('R26_POPULATION_NOTICE'), noticeId: text,
    method: literal('census-crosswalk', 'population-estimate', 'source-reconciliation'), municipalities: array(text), colleges: array(text) }),
);

export type DiagnosticDetails = Infer<typeof diagnosticDetailsShape>;

export function readDiagnosticDetails(value: unknown, code: string): DiagnosticDetails {
  if (!diagnosticDetailsShape.check(value, 'details', []) || (value as DiagnosticDetails).kind !== code)
    throw new Error(`Invalid diagnostic details for ${code}`);
  return value as DiagnosticDetails;
}
