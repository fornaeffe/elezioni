import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { collectCommonPoliticsBaseline } from './common-politics-baseline';

it('replays the M01 CP-01 cases with v2 historical inputs', async () => {
  const expected = JSON.parse(readFileSync(new URL('../../tests/fixtures/common-politics-baseline-m01-v2.json', import.meta.url), 'utf8'));
  const current = await collectCommonPoliticsBaseline();
  expect(current.records.filter(r => r.model === 'M01')).toEqual(expected.records);
}, 60_000);
