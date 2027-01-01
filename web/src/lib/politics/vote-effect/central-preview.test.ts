import { expect, it } from 'vitest';
import { voteEffectPageFixture } from '../../../../tests/fixtures/vote-effect-page-input';
import { centralVoteEffectIncrement } from './central-preview';

it('keeps h advisory, uses physical ballots once, and recomputes for N without draws', async () => {
  const { view } = await voteEffectPageFixture();
  const selection = view.request.selection;
  const ballots = selection.destinations.flatMap(d => d.physical.map(p => ({ chamber: d.location.chamber, collegeId: p.collegeId, electors: 2000, validVotes: 1500 })));
  const preview = centralVoteEffectIncrement(selection, ballots, 5);
  expect(preview.kind).toBe('central-estimate'); expect(preview.increment).toBe(10);
  expect(centralVoteEffectIncrement(selection, ballots, 100000).increment).toBe(1);
  expect(centralVoteEffectIncrement(selection, ballots.map(b => ({ ...b, validVotes: 2000 })), 5).increment).toBe(0);
  expect(() => centralVoteEffectIncrement(selection, ballots.slice(1), 5)).toThrow('MISSING_CENTRAL_BALLOT');
});
