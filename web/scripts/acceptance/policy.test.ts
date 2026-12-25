import { expect, it } from 'vitest';
import { acceptanceProfile, requireIdenticalArtifacts } from './policy';
it('requires a named profile', () => {
  expect(acceptanceProfile()).toBe('release');
  expect(acceptanceProfile('development')).toBe('development');
  expect(acceptanceProfile('extended')).toBe('extended');
  expect(() => acceptanceProfile('fast')).toThrow();
});
it('requires matching artifact membership, sizes and hashes independent of ordering', () => {
  const a = { path: 'a', bytes: 1, sha256: 'aaa' }, b = { path: 'b', bytes: 2, sha256: 'bbb' };
  expect(requireIdenticalArtifacts([a, b], [b, a]).compared).toBe(2);
  for (const warm of [[a], [a, a], [a, { ...b, bytes: 3 }], [a, { ...b, sha256: 'changed' }]])
    expect(() => requireIdenticalArtifacts([a, b], warm)).toThrow();
  expect(() => requireIdenticalArtifacts([], [])).toThrow();
});
