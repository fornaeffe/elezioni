import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { collectCommonPoliticsBaseline } from './common-politics-baseline';
import { originalFitFixture } from '../../tests/fixtures/fast-fit-input';

it('replays the M01 CP-01 cases with manual candidates confined to explicit slots', async () => {
  const expected = JSON.parse(readFileSync(new URL('../../tests/fixtures/common-politics-baseline-m01-explicit-slots.json', import.meta.url), 'utf8'));
  const current = await collectCommonPoliticsBaseline();
  expect(current.records.filter(r => r.model === 'M01')).toEqual(expected.records);

  // Assert the authored slot independently of the snapshot, including absence
  // from every other ordinary, bonus and special candidature in either chamber.
  const f = await originalFitFixture();
  const college = f.accepted.context.seats.geography.colleges.find(c => c.chamber === 'camera' && c.kind === 'ordinary')!;
  const manual = current.records.find(r => r.model === 'M01' && r.case === 'manual')!;
  expect(manual.draws).toHaveLength(1);
  for (const draw of manual.draws!) expect(draw.manualCandidateSlots).toEqual([{
    candidateId: 'cp01-person', chamber: 'camera', role: 'ordinary', locationId: college.id,
    ownerId: f.accepted.scenario.lists.camera[0].id, position: 1,
  }]);
}, 60_000);
