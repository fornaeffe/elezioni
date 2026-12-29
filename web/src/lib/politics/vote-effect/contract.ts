import { OperationError } from '../../core/operation-error';

export function voteEffectError(code: string, message: string): never {
  throw new OperationError(`VOTE_EFFECT_${code}`, message);
}

export function requireCount(value: number, label: string, minimum = 0): number {
  if (!Number.isSafeInteger(value) || value < minimum)
    voteEffectError('INVALID_COUNT', `${label}: expected a safe integer >= ${minimum}`);
  return value;
}

/** These contracts contain detached JSON data only, not maps or typed columns. */
export function freezeContract<T>(value: T): T {
  if (value !== null && typeof value === 'object' && !Object.isFrozen(value)) {
    for (const child of Object.values(value)) freezeContract(child);
    Object.freeze(value);
  }
  return value;
}
