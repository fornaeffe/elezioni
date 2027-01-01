import { describe, expect, it, vi } from 'vitest';
import { voteEffectPageFixture } from '../../../../tests/fixtures/vote-effect-page-input';
import { VoteEffectPageController } from './page-controller';
import type { VoteEffectClient } from './client';
import { voteEffectPageKey, voteEffectPageOwner } from './page-model';
import { politicsDraftKey } from '../files/draft';
import { locationKey } from '../scenario/validation';
import { serializeScenario } from '../scenario/serialization';
import { voteEffectViewSummary } from './page-model';
import { OperationError } from '../../core/operation-error';
import { createVoteEffectSnapshot } from './snapshot';

function deferred<T>() { let resolve!: (v: T) => void; const promise = new Promise<T>(r => { resolve = r; }); return { promise, resolve }; }
async function setup(processed = 5) {
  const f = await voteEffectPageFixture(5, processed), saved = new Map<string, string>([[politicsDraftKey, serializeScenario(f.scenario)]]);
  const sourceSnapshot = await createVoteEffectSnapshot(f.scenario, f.domain, f.scenario.execution.simulations);
  const runtime = {
    inspect: vi.fn(async () => ({ snapshot: sourceSnapshot, catalogue: f.catalogue })),
    index: vi.fn(async () => [] as ReturnType<typeof voteEffectViewSummary>[]),
    load: vi.fn(async () => f.view),
    prepare: vi.fn(async () => ({ note: '', preparation: { note: '' }, persistence: 'persistent' } as Awaited<ReturnType<VoteEffectClient['prepare']>>)),
    start: vi.fn(async (options: Parameters<VoteEffectClient['start']>[0], progress?: Parameters<VoteEffectClient['start']>[1]) => {
      progress?.({ phase: 'planning', completed: 0, total: 5, elapsedMs: 1, persistence: 'persistent' });
      return { ...f.view, id: options.id, request: { ...f.view.request, id: options.id } };
    }),
    resume: vi.fn(async () => f.view), delete: vi.fn(async () => undefined),
    evidence: vi.fn(async () => ({ rows: [], committedThrough: 5, nextAfter: null })),
    storage: vi.fn(async () => undefined), cancel: vi.fn(async () => undefined), close: vi.fn(async () => undefined),
  };
  const changed = vi.fn(), selected = vi.fn(), storage = { getItem: (key: string) => saved.get(key) ?? null, setItem: (key: string, value: string) => { saved.set(key, value); } };
  const controller = new VoteEffectPageController({ runtime, storage, changed, selected, uuid: () => 'page-analysis' });
  const configure = () => {
    controller.changeForm({ simulations: 5, increment: 'manual', votes: 10 });
    controller.chooseDestination('camera', locationKey(f.catalogue.destinations.find(d => d.location.chamber === 'camera' && d.location.code === '01')!.location));
  };
  return { f, saved, runtime, changed, selected, storage, controller, configure };
}
describe('vote-effect page lifecycle', () => {
  it('initializes without fitting or scrutiny, validates a standalone draft and freezes its independent N', async () => {
    const t = await setup(); await t.controller.initialize(null);
    expect(t.runtime.index).toHaveBeenCalledOnce(); expect(t.runtime.inspect).not.toHaveBeenCalled(); expect(t.runtime.prepare).not.toHaveBeenCalled();
    await t.controller.useCurrentDraft(); expect(t.runtime.inspect).toHaveBeenCalledOnce(); expect(t.controller.form.simulations).toBe(1000);
    t.configure(); const draft = t.saved.get(politicsDraftKey); await t.controller.run();
    expect(t.runtime.prepare).toHaveBeenCalledWith(t.f.scenario, 5, undefined, expect.any(Function));
    expect(t.runtime.start).toHaveBeenCalledWith(expect.objectContaining({ owner: voteEffectPageOwner, mode: 'joint', increment: { kind: 'manual', votes: 10 } }), expect.any(Function));
    expect(t.saved.get(politicsDraftKey)).toBe(draft);
    const result = t.controller.viewed;
    t.controller.changeForm({ simulations: 3 }); t.controller.setPreference('list:a', 2);
    expect(t.controller.viewed).toBe(result); expect(t.runtime.prepare).toHaveBeenCalledOnce(); expect(t.runtime.start).toHaveBeenCalledOnce();
    const reopened = new VoteEffectPageController({ runtime: t.runtime, storage: t.storage, changed: t.changed, selected: t.selected, uuid: () => 'next' });
    await reopened.initialize('page-analysis');
    expect(reopened.viewed?.layout.requested).toBe(5); expect(reopened.form.simulations).toBe(3);
    expect(reopened.preferences[t.f.view.request.key]['list:a']).toBe(2); expect(t.runtime.prepare).toHaveBeenCalledOnce();
  });
  it('shows field-specific invalid N and no-current-scenario errors before any calculation', async () => {
    const t = await setup(); t.saved.delete(politicsDraftKey); await t.controller.initialize(null); await t.controller.useCurrentDraft();
    expect(t.controller.error?.diagnostic.code).toBe('VOTE_EFFECT_NO_DRAFT');
    await t.controller.useScenario(t.f.scenario, 'file'); t.configure(); t.controller.changeForm({ simulations: 0 }); await t.controller.run();
    expect(t.controller.fields.simulations).toBeTruthy(); expect(t.runtime.prepare).not.toHaveBeenCalled();
  });
  it('prepares an advisory central h before start and reuses the prepared model without creating a session', async () => {
    const t = await setup(); await t.controller.initialize(null); await t.controller.useCurrentDraft(); t.configure();
    const centralBallots = t.f.view.request.selection.destinations.flatMap(d => d.physical.map(p =>
      ({ chamber: d.location.chamber, collegeId: p.collegeId, electors: 2000, validVotes: 1500 })));
    t.runtime.prepare.mockResolvedValue({ centralBallots, preparation: { note: '' }, persistence: 'persistent' } as Awaited<ReturnType<VoteEffectClient['prepare']>>);
    await t.controller.estimateIncrement();
    expect(t.runtime.prepare).toHaveBeenCalledWith(t.f.scenario, 5, undefined, expect.any(Function), true);
    expect(t.runtime.start).not.toHaveBeenCalled(); expect(t.controller.viewed).toBeNull();
    expect(t.controller.incrementPreview?.increment).toBe(10);
    await t.controller.estimateIncrement(); expect(t.runtime.prepare).toHaveBeenCalledOnce();
    // View-only recalculation never starts preparation or scrutiny.
    t.controller.changeForm({ simulations: 100000 }); expect(t.controller.incrementPreview?.increment).toBe(1);
    t.controller.changeForm({ simulations: 5 }); await t.controller.run();
    expect(t.runtime.prepare).toHaveBeenCalledOnce(); expect(t.runtime.start).toHaveBeenCalledOnce();
    await t.controller.useScenario(t.f.scenario, 'another source'); expect(t.controller.incrementPreview).toBeNull();
  });
  it('ignores a cancelled estimate without publishing a preview or starting a session', async () => {
    const t = await setup(); await t.controller.initialize(null); await t.controller.useCurrentDraft(); t.configure();
    const pending = deferred<Awaited<ReturnType<VoteEffectClient['prepare']>>>(); t.runtime.prepare.mockImplementation(() => pending.promise);
    const estimation = t.controller.estimateIncrement(); await t.controller.cancel();
    pending.resolve({ centralBallots: [], preparation: { note: '' }, persistence: 'persistent' } as unknown as Awaited<ReturnType<VoteEffectClient['prepare']>>);
    await estimation; expect(t.controller.incrementPreview).toBeNull(); expect(t.runtime.start).not.toHaveBeenCalled();
    expect(t.controller.busy).toBe(false); expect(t.controller.error).toBeNull();
  });
  it('clears prior operation progress when consulting a saved result or configuring another analysis', async () => {
    const t = await setup(); await t.controller.initialize(null); await t.controller.useCurrentDraft(); t.configure();
    await t.controller.run(); expect(t.controller.progress?.phase).toBe('planning');
    await t.controller.load('page-analysis'); expect(t.controller.progress).toBeNull();
    await t.controller.run(); expect(t.controller.progress?.phase).toBe('planning');
    t.controller.newAnalysis(); expect(t.controller.progress).toBeNull();
  });
  it('ignores a storage switch that finishes after navigation without changing the new route or saved settings', async () => {
    const t = await setup(); await t.controller.initialize(null);
    const pending = deferred<undefined>(); t.runtime.storage.mockImplementation(() => pending.promise);
    const switching = t.controller.switchStorage(true); t.controller.dispose();
    const before = t.saved.get(voteEffectPageKey);
    pending.resolve(undefined); await switching;
    expect(t.selected).not.toHaveBeenCalled(); expect(t.saved.get(voteEffectPageKey)).toBe(before);
    expect(t.runtime.index).toHaveBeenCalledOnce(); expect(t.controller.persistence).toBe('persistent');
  });
  it('rejects result files through bounded metadata routing and keeps the selected scenario', async () => {
    const t = await setup(); await t.controller.initialize(null); await t.controller.useCurrentDraft();
    const before = t.controller.scenario;
    await t.controller.importFile(new File([JSON.stringify({ kind: 'politics-result', schemaVersion: 1,
      selection: t.f.scenario.selection, executedScenario: t.f.scenario })], 'results.json'));
    expect(t.controller.error?.diagnostic.code).toBe('VOTE_EFFECT_SCENARIO_REQUIRED');
    expect(t.controller.scenario).toBe(before); expect(t.runtime.prepare).not.toHaveBeenCalled();
  });
  it('honors a missing local URL rather than substituting another result', async () => {
    const t = await setup(); t.runtime.load.mockRejectedValue(new OperationError('VOTE_EFFECT_NOT_FOUND', 'No local analysis'));
    await t.controller.initialize('missing');
    expect(t.controller.selected).toBe('missing'); expect(t.controller.viewed).toBeNull();
    expect(t.controller.error?.operation).toBe('load'); expect(t.runtime.prepare).not.toHaveBeenCalled();
  });
  it('cancels preparation without launching scrutiny and ignores disposed replies', async () => {
    const t = await setup(); await t.controller.initialize(null); await t.controller.useCurrentDraft(); t.configure();
    const pending = deferred<Awaited<ReturnType<VoteEffectClient['prepare']>>>(); t.runtime.prepare.mockImplementation(() => pending.promise);
    const run = t.controller.run(); await t.controller.cancel();
    pending.resolve({ preparation: {}, persistence: 'persistent' } as Awaited<ReturnType<VoteEffectClient['prepare']>>); await run;
    expect(t.runtime.start).not.toHaveBeenCalled(); expect(t.controller.error).toBeNull(); expect(t.controller.busy).toBe(false);
    const load = deferred<typeof t.f.view>(); t.runtime.load.mockImplementation(() => load.promise);
    const reading = t.controller.load('late'); t.controller.dispose(); const before = t.changed.mock.calls.length;
    load.resolve(t.f.view); await reading;
    expect(t.changed).toHaveBeenCalledTimes(before); expect(t.runtime.close).toHaveBeenCalledOnce();
  });
  it('preserves quota-failed durable results, explicitly switches storage and resumes the same request', async () => {
    const t = await setup(1); await t.controller.initialize(null); await t.controller.useCurrentDraft(); t.configure();
    t.runtime.start.mockImplementation(async (_options, progress) => {
      progress?.({ phase: 'planning', completed: 1, total: 5, elapsedMs: 1, persistence: 'persistent' });
      throw new OperationError('VOTE_EFFECT_STORAGE_QUOTA', 'quota');
    });
    await t.controller.run(); expect(t.controller.viewed?.statistics?.processed).toBe(1);
    expect(t.controller.viewed?.statistics?.requested).toBe(5); expect(t.controller.error?.diagnostic.code).toBe('VOTE_EFFECT_STORAGE_QUOTA');
    t.runtime.index.mockResolvedValue([voteEffectViewSummary(t.f.view)]);
    await t.controller.switchStorage(true);
    expect(t.runtime.storage).toHaveBeenCalledWith('temporary', { id: 'page-analysis', owner: voteEffectPageOwner });
    t.controller.changeForm({ simulations: 100 }); await t.controller.resume();
    expect(t.runtime.resume).toHaveBeenCalledWith('page-analysis', voteEffectPageOwner, expect.any(Function));
    expect(t.controller.viewed?.layout.requested).toBe(5);
    await t.controller.deleteViewed(); expect(t.controller.viewed).toBeNull(); expect(t.controller.selected).toBe('');
    expect(JSON.parse(t.saved.get(voteEffectPageKey)!).selected).toBe('');
  });
});
