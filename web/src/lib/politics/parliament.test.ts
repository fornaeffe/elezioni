import { describe, expect, it } from 'vitest';
import { addSample, emptySummary, type StatisticsOverview } from '../results/statistics';
import { rosatellumSeries } from './execution/result-presentation';
import { fixture } from './scenario/scenario.fixture';
import { parliamentLayout } from '../results/parliament-layout';
import { majoritySource } from './stored-majorities';
import { ROSATELLUM } from './scenario/schema';
import type { MajorityCatalogue } from './majority';
import { parliamentGroupLayout, parliamentGroups, parliamentSelectedSeats, parliamentSelection, toggleParliamentGroup } from './parliament';

it('uses exact original-run observations in both groupings without rounding or changing selection', () => {
  const c: MajorityCatalogue = { requested: 1000, simulation: 417, chambers: ['camera'], seats: { camera: 392 }, coalitions: [{ id: 'c', name: 'C' }], units: [
    { id: 'a', name: 'A', kind: 'list', coalition: 'c', means: { camera: 1.4 }, minimum: true, observations: { camera: { exact: 197, confirmed: 197 } } },
    { id: 'b', name: 'B', kind: 'list', coalition: 'c', means: { camera: 1.8 }, minimum: false, observations: { camera: { exact: 0, confirmed: 0 } } },
    { id: 'x', name: 'X', kind: 'list', coalition: null, means: { camera: 300 }, minimum: false, observations: { camera: { exact: null, confirmed: 5 } } },
  ] };
  const o = { requested: 1000, series: [] } as unknown as StatisticsOverview;
  const units = parliamentGroups(o, c, 'camera', 'list');
  const groups = parliamentGroups(o, c, 'camera', 'subject');
  expect(units.map(u => [u.value, u.minimum])).toEqual([[197, false], [0, false], [5, true]]);
  expect(groups[0]).toMatchObject({ value: 197, minimum: false, unitIds: ['a', 'b'] });
  expect(parliamentGroupLayout(units, groups).dots).toHaveLength(202);
  expect(parliamentSelectedSeats(c, ['a', 'b'], 'camera')).toEqual({ value: 197, minimum: false });
  expect(parliamentSelection(groups[0].unitIds, ['a'])).toBe('mixed');
});

describe('parliament presentation', () => {
  it('sums unrounded selected means once and distinguishes zero, missing and minimum values', () => {
    const catalogue: MajorityCatalogue = { requested: 3, chambers: ['camera', 'senato'], seats: { camera: 392, senato: 196 }, coalitions: [], units: [
      { id: 'a', name: 'A', kind: 'list', coalition: null, means: { camera: 100.25, senato: 50 }, minimum: false },
      { id: 'b', name: 'B', kind: 'list', coalition: null, means: { camera: 20.25, senato: 0 }, minimum: false },
      { id: 'missing', name: 'Missing', kind: 'list', coalition: null, means: {}, minimum: true },
    ] };
    expect(parliamentSelectedSeats(catalogue, ['a', 'b', 'a'], 'camera')).toEqual({ value: 120.5, minimum: false });
    expect(parliamentSelectedSeats(catalogue, ['b'], 'senato')).toEqual({ value: 0, minimum: false });
    expect(parliamentSelectedSeats(catalogue, ['missing'], 'camera')).toEqual({ value: null, minimum: true });
    expect(parliamentSelectedSeats(catalogue, ['a', 'missing'], 'camera')).toEqual({ value: 100.25, minimum: true });
    catalogue.units[0].minimum = true;
    expect(parliamentSelectedSeats(catalogue, ['a'], 'senato')).toEqual({ value: 50, minimum: true });
  });
  it('conserves Rosatellum totals in both views without assigning coalition uni seats to member lists', () => {
    const original = fixture().scenario;
    const first = original.subjects.lists[0];
    const scenario = { ...original, renewal: 'camera' as const, subjects: { ...original.subjects,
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
    const catalogue = majoritySource(scenario, ROSATELLUM, '1.0.0', overview).catalogue;
    const groups = parliamentGroups(overview, catalogue, 'camera', 'list');
    expect(groups.find(g => g.id === 'uninominal:C')).toMatchObject({ value: 6.5, color: '#123456', minimum: false, unitIds: ['uninominal:C'] });
    expect(groups.find(g => g.id === 'list:S')).toMatchObject({ value: 5, color: first.color, unitIds: ['list:S'] });
    expect(groups).toHaveLength(4);
    expect(groups.reduce((n, g) => n + (g.value ?? 0), 0)).toBe(23.5);
    const coalitions = parliamentGroups(overview, catalogue, 'camera', 'subject');
    expect(coalitions.reduce((n, g) => n + (g.value ?? 0), 0)).toBe(23.5);
    expect(coalitions.find(g => g.id === 'coalition:C')?.unitIds).toEqual([`list:${first.id}`, 'list:B', 'uninominal:C']);
    const listLayout = parliamentGroupLayout(groups, groups);
    const coalitionLayout = parliamentGroupLayout(groups, coalitions);
    expect(coalitionLayout.radius).toBe(listLayout.radius);
    expect(coalitionLayout.dots).toEqual(listLayout.dots.map(dot => ({ ...dot,
      group: coalitions.findIndex(g => g.unitIds.includes(groups[dot.group].id)) })));
    // Missing requested runs retain the denominator. The uninominal difference
    // cannot be inferred by subtracting independent lower bounds.
    overview.requested = 4;
    const incompleteCatalogue = majoritySource(scenario, ROSATELLUM, '1.0.0', overview).catalogue;
    const incomplete = parliamentGroups(overview, incompleteCatalogue, 'camera', 'list');
    expect(incomplete.every(g => g.minimum)).toBe(true);
    expect(incomplete.find(g => g.id === 'uninominal:C')?.value).toBeNull();
    expect(incomplete.find(g => g.id === 'list:S')?.value).toBe(2.5);
    expect(parliamentGroups(overview, incompleteCatalogue, 'senato', 'list')).toEqual([]);
  });

  it('groups final affiliations rather than entitlement totals, retaining zero, unknown and unaffiliated units', () => {
    const overview: StatisticsOverview = { requested: 2, saved: 2, legacy: false, colleges: [], series: [
      { ...emptySummary({ id: 'entitlement', chamber: 'camera', kind: 'subject', owner: 'coalition:c', college: null, territory: null, name: 'C', color: '#123456', order: 0 }), electedKnown: 2, electedSum: 300 },
    ] };
    const catalogue: MajorityCatalogue = { requested: 2, chambers: ['camera', 'senato'], seats: { camera: 392, senato: 196 }, coalitions: [{ id: 'c', name: 'C' }], units: [
      { id: 'list:a', name: 'Same name', coalition: 'c', kind: 'list', means: { camera: 40, senato: 20 }, minimum: false },
      { id: 'list:b', name: 'Same name', coalition: 'c', kind: 'list', means: { camera: 0, senato: 0 }, minimum: false },
      { id: 'unaffiliated', name: 'Unaffiliated', coalition: null, kind: 'unaffiliated', means: { camera: 2 }, minimum: true },
      { id: 'list:missing', name: 'Missing', coalition: null, kind: 'list', means: {}, minimum: true },
    ] };
    const groups = parliamentGroups(overview, catalogue, 'camera', 'subject');
    expect(groups).toEqual([
      { id: 'coalition:c', name: 'C', color: '#123456', value: 40, minimum: false, unitIds: ['list:a', 'list:b'] },
      { id: 'unaffiliated', name: 'Unaffiliated', color: '#64748b', value: 2, minimum: true, unitIds: ['unaffiliated'] },
      { id: 'list:missing', name: 'Missing', color: '#64748b', value: null, minimum: true, unitIds: ['list:missing'] },
    ]);
    const lists = parliamentGroups(overview, catalogue, 'camera', 'list');
    expect(lists.find(g => g.id === 'list:b')?.value).toBe(0);
    expect(parliamentGroups(overview, catalogue, 'senato', 'subject').map(g => g.id)).toEqual(groups.map(g => g.id));
    catalogue.units[1].means = {};
    expect(parliamentGroups(overview, catalogue, 'camera', 'subject')[0]).toMatchObject({ value: 40, minimum: true });
    catalogue.chambers = ['senato'];
    expect(parliamentGroups(overview, catalogue, 'camera', 'list')).toEqual([]);
    overview.requested = 0;
    expect(parliamentGroups(overview, catalogue, 'senato', 'list')).toEqual([]);
  });

  it('completes partial coalitions, removes complete groups and preserves independent selections', () => {
    const coalition = ['list:a', 'list:b', 'uninominal:c'];
    const original = ['list:a', 'list:x'];
    expect(parliamentSelection(coalition, original)).toBe('mixed');
    const selected = toggleParliamentGroup(coalition, original);
    expect(selected).toEqual(['list:a', 'list:x', 'list:b', 'uninominal:c']);
    expect(original).toEqual(['list:a', 'list:x']);
    expect(parliamentSelection(coalition, selected)).toBe(true);
    expect(toggleParliamentGroup(coalition, selected)).toEqual(['list:x']);
    expect(parliamentSelection(coalition, ['list:x'])).toBe(false);
    expect(toggleParliamentGroup(['list:a', 'list:a'], ['list:x'])).toEqual(['list:x', 'list:a']);
  });

  it('preserves every seat owner across reordered coalitions, fractional means and both chambers', () => {
    const overview: StatisticsOverview = { requested: 2, saved: 2, legacy: false, colleges: [], series: [] };
    const catalogue: MajorityCatalogue = { requested: 2, chambers: ['camera', 'senato'],
      seats: { camera: 392, senato: 196 }, coalitions: [{ id: 'y', name: 'Y' }, { id: 'x', name: 'X' }], units: [
        { id: 'list:a', name: 'A', coalition: 'x', kind: 'list', means: { camera: 1.4, senato: 0.6 }, minimum: false },
        { id: 'list:solo', name: 'Solo', coalition: null, kind: 'list', means: { camera: 1.8, senato: 0.6 }, minimum: false },
        { id: 'list:b', name: 'B', coalition: 'x', kind: 'list', means: { camera: 1.4, senato: 0.6 }, minimum: false },
        { id: 'list:c', name: 'C', coalition: 'y', kind: 'list', means: { camera: 1.8, senato: 0.6 }, minimum: false },
        { id: 'unaffiliated', name: 'Unaffiliated', coalition: null, kind: 'unaffiliated', means: { camera: 2, senato: 1 }, minimum: true },
        { id: 'list:zero', name: 'Zero', coalition: 'x', kind: 'list', means: { camera: 0, senato: 0 }, minimum: false },
        { id: 'list:missing', name: 'Missing', coalition: 'y', kind: 'list', means: {}, minimum: true },
      ] };
    for (const chamber of catalogue.chambers) {
      const lists = parliamentGroups(overview, catalogue, chamber, 'list');
      const groups = parliamentGroups(overview, catalogue, chamber, 'subject');
      const before = parliamentGroupLayout(lists, lists);
      const after = parliamentGroupLayout(lists, groups);
      expect(after.radius).toBe(before.radius);
      expect(after.dots).toHaveLength(before.dots.length);
      before.dots.forEach((dot, i) => {
        const unit = catalogue.units[dot.group];
        const owner = unit.coalition === null ? unit.id : `coalition:${unit.coalition}`;
        expect(after.dots[i]).toEqual({ x: dot.x, y: dot.y, group: groups.findIndex(g => g.id === owner) });
      });
      expect(parliamentGroupLayout(lists, lists)).toEqual(before);
      expect(before.dots.some(d => lists[d.group].id === 'list:zero' || lists[d.group].id === 'list:missing')).toBe(false);
    }
    // Rounding the aggregate would steal Solo's seat: X would get three
    // instead of the two assigned to its constituent lists.
    const lists = parliamentGroups(overview, catalogue, 'camera', 'list');
    const groups = parliamentGroups(overview, catalogue, 'camera', 'subject');
    const layout = parliamentGroupLayout(lists, groups);
    expect(layout.dots.filter(d => groups[d.group].id === 'coalition:x')).toHaveLength(2);
    expect(layout.dots.filter(d => groups[d.group].id === 'list:solo')).toHaveLength(2);
    expect(parliamentGroupLayout([], [])).toEqual({ dots: [], radius: 0, interior: { x: 260, y: 260, radius: 110 } });
  });

  it('keeps rounding bounded and draws distinct seats inside the semicircle', () => {
    for (const values of [[], [0], [0.2], [1], [1.5, 1.5, 1.5], [100.3, 70.6, 25.1], [200.2, 100.4, 91.4]]) {
      const layout = parliamentLayout(values);
      expect(layout.dots).toHaveLength(Math.round(values.reduce((n, v) => n + v, 0)));
      values.forEach((value, group) => expect(Math.abs(layout.dots.filter(d => d.group === group).length - value)).toBeLessThan(1));
      for (const dot of layout.dots) {
        expect(Math.hypot(dot.x - layout.interior.x, dot.y - layout.interior.y) - layout.radius)
          .toBeGreaterThan(layout.interior.radius);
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
