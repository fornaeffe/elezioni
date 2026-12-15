import { describe, expect, it } from 'vitest';
import { addSample, emptySummary, type StatisticsOverview } from '../results/statistics';
import { rosatellumSeries } from './execution/result-presentation';
import { fixture } from './scenario/scenario.fixture';
import { parliamentGroups } from './parliament';
import { parliamentLayout } from '../results/parliament-layout';

describe('parliament presentation', () => {
  it('conserves Rosatellum totals in both views without assigning coalition uni seats to member lists', () => {
    const original = fixture().scenario;
    const first = original.subjects.lists[0];
    const scenario = { ...original, subjects: { ...original.subjects,
      coalitions: [{ id: 'C', name: 'Coalizione', color: '#123456', chambers: ['camera' as const, 'senato' as const] }],
      lists: [{ ...first, coalitionId: 'C' }, { ...first, id: 'B', name: 'B', coalitionId: 'C' },
        { ...first, id: 'S', name: 'Singola', coalitionId: null }] } };
    const table = rosatellumSeries(scenario, [1, 2].map(sim => ({ ramo: 'camera' as const, sim,
      seatVoteByList: new Map([[first.id, { voteShare: 40, seats: 8 }], ['B', { voteShare: 30, seats: 4 }], ['S', { voteShare: 30, seats: 3 }]]),
      seatVoteByCoalition: new Map([['coalition:C', { voteShare: 70, seats: 17 + sim }], ['list:S', { voteShare: 30, seats: 5 }]]) })));
    const overview: StatisticsOverview = { requested: 2, saved: 2, legacy: false, colleges: [], series: [] };
    for (const row of table.rows) {
      const id = String(row.Owner) + row.Kind;
      let summary = overview.series.find(s => s.id === id);
      if (!summary) {
        summary = emptySummary({ id, chamber: 'camera', kind: row.Kind as 'list' | 'subject', owner: String(row.Owner),
          college: null, territory: null, name: String(row.Name), color: String(row.Color), order: Number(row.Order) });
        overview.series.push(summary);
      }
      addSample(summary, { resultId: 'test', series: id, simulation: Number(row.Simulation), x: Number(row['Vote share %']),
        y: Number(row.Elected), confirmed: Number(row.Confirmed), ordinary: Number(row.Ordinary), bonus: 0, special: 0, taa: 0, entitled: null });
    }
    const groups = parliamentGroups(overview, 'camera', 'list', false, scenario.subjects.lists);
    expect(groups.find(g => g.name === 'Coalizione · uninominali')).toMatchObject({ mean: 6.5, color: '#123456', minimum: false });
    expect(groups.find(g => g.name === 'Singola · uninominali')).toMatchObject({ mean: 2, color: first.color });
    expect(groups.reduce((n, g) => n + g.mean, 0)).toBe(23.5);
    expect(parliamentGroups(overview, 'camera', 'subject', false, scenario.subjects.lists).reduce((n, g) => n + g.mean, 0)).toBe(23.5);
    expect(parliamentGroups(overview, 'senato', 'list', false, scenario.subjects.lists)).toEqual([]);
    // Missing requested runs remain lower bounds with the requested denominator.
    overview.requested = 4;
    const incomplete = parliamentGroups(overview, 'camera', 'list', false, scenario.subjects.lists);
    expect(incomplete.every(g => g.minimum)).toBe(true);
    expect(incomplete.reduce((n, g) => n + g.mean, 0)).toBe(11.75);
    // Reform affiliations already cover every category: no residual buckets.
    expect(parliamentGroups(overview, 'camera', 'list', true, scenario.subjects.lists)).toHaveLength(3);
  });

  it('keeps rounding bounded and draws distinct seats inside the semicircle', () => {
    for (const values of [[], [0], [0.2], [1], [1.5, 1.5, 1.5], [100.3, 70.6, 25.1], [200.2, 100.4, 91.4]]) {
      const layout = parliamentLayout(values);
      expect(layout.dots).toHaveLength(Math.round(values.reduce((n, v) => n + v, 0)));
      values.forEach((value, group) => expect(Math.abs(layout.dots.filter(d => d.group === group).length - value)).toBeLessThan(1));
      for (const dot of layout.dots) {
        expect(dot.x - layout.radius).toBeGreaterThanOrEqual(0);
        expect(dot.x + layout.radius).toBeLessThanOrEqual(520);
        expect(dot.y - layout.radius).toBeGreaterThanOrEqual(0);
        expect(dot.y + layout.radius).toBeLessThanOrEqual(280);
      }
      for (let i = 0; i < layout.dots.length; i++) for (const other of layout.dots.slice(i + 1)) {
        const dot = layout.dots[i];
        expect(Math.hypot(dot.x - other.x, dot.y - other.y)).toBeGreaterThan(2 * layout.radius);
      }
    }
  });
});
