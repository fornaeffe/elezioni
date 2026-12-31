import { expect, it, vi } from 'vitest';
import { commonPoliticsFixture } from '../../../../tests/fixtures/common-politics-input';
import { REFORM, ROSATELLUM } from '../scenario/schema';
import { inspectVoteEffectScenario } from './inspection';

it.each([[REFORM, 'M01'], [REFORM, 'M02'], [ROSATELLUM, 'M01'], [ROSATELLUM, 'M02']] as const)(
  'inspects %s/%s without requesting original columns or fitting', async (law, model) => {
    const f = await commonPoliticsFixture(law, model), chunks = vi.fn(async () => { throw new Error('No original columns during inspection'); });
    const info = await inspectVoteEffectScenario(f.scenario, { ...f.readers, sourceChunk: chunks });
    expect(info.snapshot.scenario).toEqual(f.scenario); expect(info.catalogue.destinations.length).toBeGreaterThan(0);
    expect(chunks).not.toHaveBeenCalled();
  }, 60000);
