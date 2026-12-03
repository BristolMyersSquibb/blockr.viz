/* model-aggregated.js: panels, group order, colour levels, counts,
 * distribution slots and the click filter, on small frames. */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const { loadPure, plain } = require('./load');
const { summarizeStat } = require('../agg-reference');

const C = loadPure({ roles: true });

const cat = (name, extra) => ({ name, class: 'string', ...extra });
const num = (name) => ({ name, class: 'number' });
const COLUMNS = [cat('T', { label: 'Term' }), cat('ID'), cat('ARM'), cat('SEV'), num('V'),
                 num('D'), cat('SEX', { levels: ['M', 'F', 'U'] })];

const ROWS = [
  { T: 'Rash', ID: 'S01', ARM: 'B', SEV: 'MILD', V: 4, D: 3, SEX: 'F' },
  { T: 'Nausea', ID: 'S01', ARM: 'B', SEV: 'SEVERE', V: 2, D: 1, SEX: 'F' },
  { T: 'Rash', ID: 'S02', ARM: 'A', SEV: null, V: 1, D: 9, SEX: 'M' },
  { T: null, ID: 'S02', ARM: 'A', SEV: 'MILD', V: 7, D: 2, SEX: 'M' },
  { T: 'Fever', ID: 'S03', ARM: 'A', SEV: 'MILD', V: null, D: 4, SEX: 'M' },
  { T: 'Rash', ID: 'S03', ARM: 'A', SEV: 'SEVERE', V: 6, D: 5, SEX: 'M' }
];

// A vertical bar of row counts per T: the category is x, the measure y.
const BASE = { type: 'bar', category: 'T', orientation: 'vertical', func: 'count', drill: 'auto',
               sort_by: 'value', sort_dir: 'desc' };

const settingsOf = (cfg, columns = COLUMNS) => C.model.settings({ ...BASE, ...cfg }, columns);

const build = (cfg, rows = ROWS, columns = COLUMNS, derived = {}) => C.model.aggregated(
  { rows, ix: new C.RowIndex(), columns, cfg: settingsOf(cfg, columns), derived });

const groupsOf = (m) => plain(m.panels.map((p) => p.groups));

test('a missing group is its own level; missing drop removes it', () => {
  const m = build({});
  assert.strictEqual(m.empty, null);
  assert.strictEqual(m.single, true);
  // Rash 3, then the ties in first-seen order of the cells.
  assert.deepStrictEqual(groupsOf(m), [['Rash', 'Nausea', '', 'Fever']]);
  assert.deepStrictEqual(groupsOf(build({ missing: 'drop' })), [['Rash', 'Nausea', 'Fever']]);
  // Drop also removes a row whose colour is missing.
  const c = build({ color: 'SEV', missing: 'drop' });
  assert.deepStrictEqual(plain(c.colors), ['MILD', 'SEVERE']);
  assert.strictEqual(C.model.cellOf(c, c.panels[0], 'Rash', 'MILD').value, 1);
});

test('no cells: the empty state', () => {
  const m = build({ missing: 'drop' }, [{ T: null, ID: 'S01' }]);
  assert.match(m.empty.message, /No data to chart/);
});

test('group order: value, alpha, factor levels, data, a column', () => {
  assert.deepStrictEqual(groupsOf(build({ sort_dir: 'asc' })), [['Nausea', '', 'Fever', 'Rash']]);
  assert.deepStrictEqual(groupsOf(build({ sort_by: 'alpha', sort_dir: 'asc' })),
                         [['', 'Fever', 'Nausea', 'Rash']]);
  // Factor levels win over the alphabet, and unused levels drop out.
  assert.deepStrictEqual(groupsOf(build({ category: 'SEX', sort_by: 'alpha', sort_dir: 'asc' })),
                         [['M', 'F']]);
  assert.deepStrictEqual(groupsOf(build({ sort_by: 'data', sort_dir: 'asc' })),
                         [['Rash', 'Nausea', '', 'Fever']]);
  assert.deepStrictEqual(groupsOf(build({ sort_by: 'data', sort_dir: 'desc' })),
                         [['Fever', '', 'Nausea', 'Rash']]);
  // The smallest D per group, ascending.
  assert.deepStrictEqual(groupsOf(build({ sort_by: 'D', sort_dir: 'asc' })),
                         [['Nausea', '', 'Rash', 'Fever']]);
  // A bridge keeps the data order whatever the sort says.
  assert.deepStrictEqual(groupsOf(build({ type: 'waterfall', sort_by: 'value' })),
                         [['Rash', 'Nausea', '', 'Fever']]);
});

test('data order: a date or a number in its own order, whatever the row order', () => {
  const cols = [{ name: 'day', class: 'date' }, num('dose'), num('V')];
  const rows = [
    { day: '2025-03-01', dose: 20, V: 1 }, { day: '2025-01-01', dose: 5, V: 9 },
    { day: null, dose: 10, V: 2 }, { day: '2025-02-01', dose: null, V: 4 }
  ];
  const sorted = (cfg) => groupsOf(build({ value: 'V', func: 'sum', sort_by: 'data',
                                           sort_dir: 'asc', ...cfg }, rows, cols));
  assert.deepStrictEqual(sorted({ category: 'day' }), [['2025-01-01', '2025-02-01', '2025-03-01', '']]);
  assert.deepStrictEqual(sorted({ category: 'dose' }), [['5', '10', '20', '']]);
  assert.deepStrictEqual(sorted({ category: 'dose', sort_dir: 'desc' }), [['', '20', '10', '5']]);
});

test('the default sort follows the category column', () => {
  const cols = [cat('country'), cat('quarter', { levels: ['Q1', 'Q2'] }),
                { name: 'day', class: 'date' }, num('year'), num('V')];
  const dflt = (category, extra) => {
    const cfg = { type: 'bar', category, ...extra };
    C.model.defaults(cfg, cols);
    return [cfg.sort_by, cfg.sort_dir];
  };
  assert.deepStrictEqual(dflt('country'), ['value', 'desc']);
  assert.deepStrictEqual(dflt('quarter'), ['data', 'asc']);
  assert.deepStrictEqual(dflt('day'), ['data', 'asc']);
  assert.deepStrictEqual(dflt('year'), ['data', 'asc']);
  // A set sort stays; an unset direction follows it.
  assert.deepStrictEqual(dflt('day', { sort_by: 'value' }), ['value', 'desc']);
  assert.deepStrictEqual(dflt('country', { sort_by: 'data' }), ['data', 'asc']);
  assert.deepStrictEqual(dflt('country', { sort_by: 'alpha' }), ['alpha', 'asc']);
  // Boxplot keeps data order on a text category.
  assert.deepStrictEqual(dflt('country', { type: 'boxplot' }), ['data', 'asc']);

});

test('colour levels follow the scale order, then factor levels, then the alphabet', () => {
  assert.deepStrictEqual(plain(build({ color: 'SEV' }).colors), ['', 'MILD', 'SEVERE']);
  const scaled = build({ color: 'SEV' }, ROWS, COLUMNS,
                       { scales: { var: 'SEV', order: ['SEVERE', 'MILD'] } });
  assert.deepStrictEqual(plain(scaled.colors), ['SEVERE', 'MILD', '']);
  assert.deepStrictEqual(plain(build({ category: 'T', color: 'SEX' }).colors), ['M', 'F']);
});

test('facets: fixed scales share one group order, free scales keep their own', () => {
  const fixed = build({ facet: 'ARM' });
  assert.strictEqual(fixed.single, false);
  assert.deepStrictEqual(plain(fixed.panels.map((p) => [p.facet, p.label])),
                         [['A', 'A'], ['B', 'B']]);
  assert.deepStrictEqual(groupsOf(fixed), [['Rash', 'Nausea', '', 'Fever'],
                                           ['Rash', 'Nausea', '', 'Fever']]);
  const free = build({ facet: 'ARM', facet_scales: 'free' });
  assert.deepStrictEqual(groupsOf(free), [['Rash', '', 'Fever'], ['Rash', 'Nausea']]);
  // Facet counts on the strip.
  const counted = build({ facet: 'ARM', show_n: 'facet', id: 'ID' });
  assert.deepStrictEqual(plain(counted.panels.map((p) => p.label)), ['A (N\u00a0=\u00a02)', 'B (N\u00a0=\u00a01)']);
});

test('show_n axis: rows, or distinct id, per panel', () => {
  const rows = build({ show_n: 'axis' });
  assert.deepStrictEqual(plain(rows.panels[0].axisCounts), { Rash: 3, Nausea: 1, '': 1, Fever: 1 });
  const ids = build({ facet: 'ARM', show_n: 'axis', id: 'ID' });
  assert.deepStrictEqual(plain(ids.panels.map((p) => p.axisCounts)),
                         [{ Rash: 2, '': 1, Fever: 1 }, { Rash: 1, Nausea: 1 }]);
  assert.strictEqual(build({}).panels[0].axisCounts, null);
});

test('tooltip fields: the first row of each group in the panel', () => {
  const m = build({ facet: 'ARM', tooltip: ['ID', 'SEV'] });
  assert.deepStrictEqual(plain(m.ttFields), ['ID', 'SEV']);
  assert.deepStrictEqual(plain(m.panels[0].ttRep.Rash), ['S02', '']);
  assert.deepStrictEqual(plain(m.panels[1].ttRep.Rash), ['S01', 'MILD']);
});

test('summarizeStat: quartiles, Tukey fences clipped to the data, sd and se', () => {
  const v = [1, 2, 3, 4, 100];
  assert.deepStrictEqual(plain(summarizeStat(v, 'median_q1_q3')), { center: 3, lo: 2, hi: 4 });
  assert.deepStrictEqual(plain(summarizeStat(v, 'tukey')), { center: 3, lo: 1, hi: 7 });
  assert.deepStrictEqual(plain(summarizeStat(v, 'min_max')), { center: 3, lo: 1, hi: 100 });
  const sd = summarizeStat([2, 4], 'mean_sd');
  assert.strictEqual(sd.center, 3);
  assert.ok(Math.abs(sd.hi - (3 + Math.SQRT2)) < 1e-12);
  assert.deepStrictEqual(plain(summarizeStat([5], 'mean_se')), { center: 5, lo: 5, hi: 5 });
  assert.strictEqual(summarizeStat([], 'tukey'), null);
});

test('B8: the 10th-90th percentile draws that range around the median, not Q1-Q3', () => {
  const v = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
  assert.deepStrictEqual(plain(summarizeStat(v, 'p10_p90')), { center: 5, lo: 1, hi: 9 });
  assert.deepStrictEqual(plain(summarizeStat(v, 'median_q1_q3')),
                         { center: 5, lo: 2.5, hi: 7.5 });
});

test('B10: a distribution panel finds its rows by the shared key, a missing facet too', () => {
  const rows = [{ G: 'a', F: null, V: 1 }, { G: 'a', F: null, V: 3 }, { G: 'a', F: 'p', V: 10 }];
  const cols = [cat('G'), cat('F'), num('V')];
  const m = build({ type: 'boxplot', category: 'G', facet: 'F', value: 'V',
                    sort_by: 'data', sort_dir: 'asc' }, rows, cols);
  assert.deepStrictEqual(plain(m.panels.map((p) => [p.facet, p.slots[0].n, p.slots[0].body.center])),
                         [['', 2, 2], ['p', 1, 10]]);
});

test('boxplot slots: one per group, the five numbers, the outliers past the whiskers', () => {
  const rows = [1, 2, 3, 4, 100].map((V) => ({ G: 'a', V, C: 'x' }))
    .concat([{ G: 'b', V: null, C: 'y' }, { G: 'b', V: 5, C: 'y' }]);
  const cols = [cat('G'), num('V'), cat('C')];
  const cfg = { type: 'boxplot', category: 'G', value: 'V',
                sort_by: 'data', sort_dir: 'asc', box_points: 'outliers' };
  const m = build(cfg, rows, cols);
  const s = m.panels[0].slots;
  assert.deepStrictEqual(plain(s.map((x) => [x.cat, x.n, x.body, x.whisker, x.outliers])), [
    ['a', 5, { center: 3, lo: 2, hi: 4 }, { lo: 1, hi: 7 }, [100]],
    ['b', 1, { center: 5, lo: 5, hi: 5 }, { lo: 5, hi: 5 }, []]
  ]);
  // A colour split: a slot per (group, level) with rows, group-major.
  const split = build({ ...cfg, color: 'C' }, rows, cols);
  assert.strictEqual(split.split, true);
  assert.deepStrictEqual(plain(split.panels[0].slots.map((x) => [x.group, x.level])),
                         [['a', 'x'], ['b', 'y']]);
  assert.strictEqual(split.panels[0].slots[0].cat, 'a\u0000x');
  // No numeric value: nothing to summarise.
  const none = build({ type: 'boxplot', category: 'G', value: null }, rows, cols);
  assert.strictEqual(none.noValue, true);
  assert.strictEqual(none.panels[0].slots, null);
});

test('a box plot faceted by a column the data lacks has no empty slots', () => {
  // A board adds its Subgroup column only once a subgroup is picked.
  const rows = [{ G: 'a', C: 'x', V: 1 }, { G: 'a', C: 'y', V: 2 }, { G: 'b', C: 'x', V: 3 }];
  const cols = [cat('G'), cat('C'), num('V')];
  const m = build({ type: 'boxplot', category: 'G', color: 'C', facet: 'Subgroup', value: 'V',
                    sort_by: 'data', sort_dir: 'asc' }, rows, cols);
  assert.strictEqual(m.facet, null);
  assert.strictEqual(m.panels.length, 1);
  assert.deepStrictEqual(plain(m.panels[0].slots.map((x) => x.cat)), ['a\u0000x', 'a\u0000y', 'b\u0000x']);
});

test('a bar chart coloured and faceted by an all-NA column draws one unsplit panel', () => {
  // Upstream switches the split off by filling the column with NA.
  const rows = [{ G: 'a', S: null }, { G: 'a', S: null }, { G: 'b', S: null }];
  const cols = [cat('G'), cat('S', { all_na: true })];
  for (const missing of ['level', 'drop']) {
    const m = build({ type: 'bar', category: 'G', color: 'S', facet: 'S', missing }, rows, cols);
    assert.strictEqual(m.facet, null);
    // No colour level, so no unnamed swatch in the legend.
    assert.deepStrictEqual(plain(m.colors), []);
    assert.strictEqual(m.panels.length, 1);
  }
});

test('a distribution over an all-NA category draws one box over every row', () => {
  // Upstream switches the category off by filling it with NA: one slot,
  // keyed '' as the cells key a missing group, holding all the rows.
  const rows = [1, 2, 3, 4, 5].map((V) => ({ G: null, V }));
  const cols = [cat('G', { all_na: true }), num('V')];
  for (const type of ['boxplot', 'pointrange']) {
    const m = build({ type, category: 'G', value: 'V' }, rows, cols);
    assert.strictEqual(m.empty, null);
    assert.deepStrictEqual(groupsOf(m), [['']], type);
    const s = m.panels[0].slots;
    assert.deepStrictEqual(plain(s.map((x) => [x.cat, x.n])), [['', 5]], type);
    assert.notStrictEqual(s[0].body, null, type);
  }
  // A missing group beside others is its own box, not an empty one.
  const some = build({ type: 'boxplot', category: 'G', value: 'V', sort_by: 'data', sort_dir: 'asc' },
                     rows.map((r, i) => ({ ...r, G: i < 2 ? 'a' : null })), [cat('G'), num('V')]);
  assert.deepStrictEqual(plain(some.panels[0].slots.map((x) => [x.cat, x.n])), [['a', 2], ['', 3]]);
});

test('a facet with one panel keeps no empty distribution slot', () => {
  // Every row in one facet value (or a facet column with nothing in it, or
  // one the column list has not caught up with): one panel, no grid to
  // line up, so the slots without rows go.
  const rows = [{ G: 'a', C: 'x', F: 'p', V: 1 }, { G: 'a', C: 'y', F: 'p', V: 2 },
                { G: 'b', C: 'x', F: 'p', V: 3 }];
  const cols = [cat('G'), cat('C'), cat('F'), num('V')];
  for (const type of ['boxplot', 'pointrange']) {
    const m = build({ type, category: 'G', color: 'C', facet: 'F', value: 'V',
                      sort_by: 'data', sort_dir: 'asc' }, rows, cols);
    assert.strictEqual(m.panels.length, 1);
    assert.deepStrictEqual(plain(m.panels[0].slots.map((x) => x.cat)),
                           ['a\u0000x', 'a\u0000y', 'b\u0000x'], type);
  }
  const blank = rows.map((r) => ({ ...r, F: null }));
  const m = build({ type: 'boxplot', category: 'G', color: 'C', facet: 'F', value: 'V',
                    sort_by: 'data', sort_dir: 'asc' }, blank, cols);
  assert.deepStrictEqual(plain(m.panels[0].slots.map((x) => x.cat)),
                         ['a\u0000x', 'a\u0000y', 'b\u0000x']);
});

test('a fixed facet grid keeps every distribution slot in every panel', () => {
  const rows = [{ G: 'a', C: 'x', F: 'p', V: 1 }, { G: 'b', C: 'y', F: 'q', V: 2 }];
  const cols = [cat('G'), cat('C'), cat('F'), num('V')];
  const cfg = { type: 'pointrange', category: 'G', color: 'C', facet: 'F', value: 'V',
                sort_by: 'data', sort_dir: 'asc' };
  const slots = (m) => plain(m.panels.map((p) => p.slots.map((s) => [s.cat, s.n])));
  assert.deepStrictEqual(slots(build(cfg, rows, cols)), [
    [['a\u0000x', 1], ['a\u0000y', 0], ['b\u0000x', 0], ['b\u0000y', 0]],
    [['a\u0000x', 0], ['a\u0000y', 0], ['b\u0000x', 0], ['b\u0000y', 1]]]);
  assert.deepStrictEqual(slots(build({ ...cfg, facet_scales: 'free' }, rows, cols)),
                         [[['a\u0000x', 1]], [['b\u0000y', 1]]]);
});

test('the mark a click lands on: a bar segment, a split box', () => {
  const bar = build({ color: 'SEV' });
  const at = (m, cfg, p) => plain(C.model.aggregatedMarkAt(m, settingsOf(cfg), p));
  assert.deepStrictEqual(at(bar, { color: 'SEV' },
                            { componentType: 'series', name: 'Rash', seriesName: 'MILD' }),
                         { group: 'Rash', level: 'MILD' });
  assert.strictEqual(at(bar, { color: 'SEV' }, { componentType: 'series', name: '' }), null);
  assert.strictEqual(at(bar, { color: 'SEV' }, { componentType: 'markLine', name: 'Rash' }), null);
  const wf = build({ type: 'waterfall' });
  assert.deepStrictEqual(at(wf, { type: 'waterfall' }, { name: 'Rash', seriesName: 'delta' }),
                         { group: 'Rash', level: null });
  const box = build({ type: 'boxplot', category: 'V', orientation: 'horizontal', color: 'SEV' });
  assert.deepStrictEqual(at(box, { type: 'boxplot', category: 'V', orientation: 'horizontal', color: 'SEV' }, { name: 'Rash\u0000MILD' }),
                         { group: 'Rash', level: 'MILD' });
});

test('keys: group, colour where it splits the mark, facet in a panel (D2, D3)', () => {
  const keys = (cfg, fv, g, lv) => plain(C.model.aggregatedKeys(settingsOf(cfg), fv, g, lv));
  assert.deepStrictEqual(keys({}, '__all__', 'Rash', null), { T: 'Rash' });
  assert.deepStrictEqual(keys({ color: 'SEV', facet: 'ARM' }, 'A', 'Rash', 'MILD'),
                         { T: 'Rash', SEV: 'MILD', ARM: 'A' });
});

test('a click sends the keys, a missing one as null; a drill column its values', () => {
  const ix = new C.RowIndex();
  const send = (cfg, keys) => plain(C.model.aggregatedClick(settingsOf(cfg), keys,
    () => C.model.rowsUnder(ROWS, ix, keys)));
  assert.deepStrictEqual(send({ color: 'SEV' }, { T: 'Rash', SEV: 'MILD' }),
                         { T: ['Rash'], SEV: ['MILD'] });
  // A missing value is a key too: sent as null, for R's is.na().
  assert.deepStrictEqual(send({ color: 'SEV' }, { T: 'Rash', SEV: '' }), { T: ['Rash'], SEV: [null] });
  assert.deepStrictEqual(send({}, { T: '' }), { T: [null] });
  assert.deepStrictEqual(send({ facet: 'ARM' }, { T: 'Rash', ARM: '' }), { T: ['Rash'], ARM: [null] });
  // An explicit drill column: its values in the rows under the mark only.
  assert.deepStrictEqual(send({ color: 'SEV', drill: 'ID' }, { T: 'Rash', SEV: 'SEVERE' }),
                         { ID: ['S03'] });
  assert.deepStrictEqual(send({ drill: 'ID', facet: 'ARM' }, { T: 'Rash', ARM: 'A' }),
                         { ID: ['S02', 'S03'] });
  assert.strictEqual(send({ drill: '' }, { T: 'Rash' }), null);
});

test('summarizeStat: mean_2sd is two sd around the mean, p5_p95 the 5th to 95th percentile', () => {
  const s = summarizeStat([2, 4], 'mean_2sd');
  assert.strictEqual(s.center, 3);
  assert.ok(Math.abs(s.lo - (3 - 2 * Math.SQRT2)) < 1e-12);
  assert.ok(Math.abs(s.hi - (3 + 2 * Math.SQRT2)) < 1e-12);
  const v = [];
  for (let i = 0; i <= 100; i++) v.push(i);
  assert.deepStrictEqual(plain(summarizeStat(v, 'p5_p95')), { center: 50, lo: 5, hi: 95 });
});
