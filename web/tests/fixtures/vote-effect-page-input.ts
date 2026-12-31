import { voteEffectFixture } from '../../src/lib/politics/vote-effect/vote-effect.fixture';
import { createVoteEffectRequest, createVoteEffectSnapshot } from '../../src/lib/politics/vote-effect/snapshot';
import { createVoteEffectResultLayout, VoteEffectAccumulator } from '../../src/lib/politics/vote-effect/aggregation';
import { VoteEffectPlanner } from '../../src/lib/politics/vote-effect/planning';
import { voteEffectPageOwner } from '../../src/lib/politics/vote-effect/page-model';
import type { VoteEffectSessionView } from '../../src/lib/politics/vote-effect/session';
import type { VoteEffectDeltaBatch } from '../../src/lib/politics/vote-effect/types';

/** Constructed UI observations: four known changes remain useful; remaining
 * pairs are represented with the same conservative VE-02 contracts as workers. */
export async function voteEffectPageFixture(n = 5, processed = n) {
  const f = voteEffectFixture();
  f.scenario.name = 'Scenario della pagina effetto del voto';
  f.scenario.lawSettings[f.scenario.selection.scrutiny.id].filings[1].locations = [...f.scenario.lawSettings[f.scenario.selection.scrutiny.id].filings[0].locations];
  const request = await createVoteEffectRequest(await createVoteEffectSnapshot(f.scenario, f.domain, n), f.catalogue,
    { id: 'page-analysis', owner: voteEffectPageOwner, destinations: f.catalogue.destinations.filter(d => d.location.code === '01').map(d => d.location), increment: { kind: 'manual', votes: 10 } });
  const layout = createVoteEffectResultLayout(request, { camera: 6, senato: 3 }), accumulator = new VoteEffectAccumulator(request, layout, 10), planner = new VoteEffectPlanner(request);
  for (let simulation = 1; simulation <= n; simulation++) planner.observe({ simulation, kind: 'available',
    ballots: request.selection.destinations.flatMap(d => d.physical.map(p => ({ chamber: d.location.chamber, collegeId: p.collegeId, electors: 2000, validVotes: 1500 }))) });
  for (let simulation = 1; simulation <= processed; simulation++) {
    const delta: VoteEffectDeltaBatch = { simulation, layoutKey: layout.key, alternatives: request.selection.alternatives.filter(a => !a.issues.length).map(a => ({ listId: a.listId,
      differences: layout.cells.map(c => {
        const unit = layout.units[c.unit].id, ch = layout.scopes[c.scope].chambers;
        const value = simulation > 4 || a.listId !== 'a' ? 0 : (unit === 'list:a' ? 1 : unit === 'list:b' ? -1 : 0) * (ch.length === 2 ? 2 : 1);
        return { lower: value, upper: value };
      }) })) };
    accumulator.observe(delta);
  }
  const view: VoteEffectSessionView = { id: request.id, owner: request.owner, revision: processed + n, updatedAt: '2026-12-31T12:00:00.000Z', request, layout,
    phase: processed === n ? 'complete' : 'analysis', planning: planner.checkpoint(), plan: planner.finish(), statistics: accumulator.statistics(),
    binding: { implementationId: 'constructed-analysis', politicsImplementation: 'constructed-model', packetSha256: 'a'.repeat(64),
      checkpointSha256: 'b'.repeat(64), preparationKey: 'fit', generationKey: 'generation', assemblyKey: 'assembly' } };
  return { ...f, view };
}
