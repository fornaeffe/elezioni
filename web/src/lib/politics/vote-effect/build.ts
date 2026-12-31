declare const __VOTE_EFFECT_IMPLEMENTATION__: string;
export const voteEffectImplementation = typeof __VOTE_EFFECT_IMPLEMENTATION__ === 'undefined' ? undefined : __VOTE_EFFECT_IMPLEMENTATION__;
export const voteEffectImplementationEntries = [
  'web/src/lib/workers/vote-effect.worker.ts', 'web/src/lib/workers/vote-effect-compute.worker.ts',
] as const;
