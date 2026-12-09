/* `ref_lines` on a boxplot and a point range: the cells bring each column's mean and count
 * (R/chart-cells.R, tests/js/cells.js), the model takes a panel's mean over its cells
 * (model-aggregated.js) and the option draws a dashed line per column on the value axis beside
 * the `value_lines` (option-distribution.js). */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const { loadViz, plain, measure } = require('./load');

const V = loadViz();
const C = V.chart;

const cat = (name, extra) => ({ name, class: 'string', ...extra });
const num = (name, extra) => ({ name, class: 'number', ...extra });
const COLUMNS = [cat('PARAM'), cat('ARM'), num('VAL'), num('LLN'), num('ULN', { label: 'Upper limit' }),
                 num('NONE')];
const ROWS = [
  { PARAM: 'ALT', ARM: 'A', VAL: 20, LLN: 10, ULN: 40, NONE: null },
  { PARAM: 'ALT', ARM: 'A', VAL: 25, LLN: 10, ULN: 40, NONE: null },
  { PARAM: 'ALT', ARM: 'B', VAL: 30, LLN: 10, ULN: 42, NONE: null },
  { PARAM: 'ALT', ARM: 'B', VAL: 35, LLN: 10, ULN: 42, NONE: null },
  { PARAM: 'ALT', ARM: 'B', VAL: 38, LLN: 10, ULN: 42, NONE: null },
  { PARAM: 'CRP', ARM: 'A', VAL: 1, LLN: null, ULN: 5, NONE: null },
  { PARAM: 'CRP', ARM: 'B', VAL: 3, LLN: null, ULN: 5, NONE: null }
];
const BASE = { type: 'boxplot', category: 'ARM', value: 'VAL', orientation: 'vertical', drill: 'auto' };

const build = (cfg, rows = ROWS) => {
  const c = C.model.settings({ ...BASE, ...cfg }, COLUMNS);
  const m = C.model.aggregated({ rows, ix: new C.RowIndex(), columns: COLUMNS, cfg: c, derived: {} });
  const o = C.option.aggregated(m, { cfg: c, derived: {}, columns: COLUMNS, ink: C.INK_DEFAULT,
                                     theme: null, measure, widths: [600, 600] });
  return { m, o };
};
const markData = (opt) => {
  const s = opt.series.find((x) => x.markLine);
  return s ? s.markLine.data : [];
};
const refLines = (opt) => markData(opt).filter((d) => d.label && typeof d.label.formatter === 'function');

for (const type of ['boxplot', 'pointrange']) {
  test(`${type} ref_lines: a line per column at its mean among the panel's rows, per facet`, () => {
    const { m, o } = build({ type, facet: 'PARAM', ref_lines: ['LLN', 'ULN', 'NONE', 'ABSENT'] });
    // ALT: LLN 10; ULN over the rows, 2 x 40 and 3 x 42, not over the cells (41).
    assert.deepStrictEqual(plain(m.panels.map((p) => p.refLines)), [
      [{ col: 'LLN', value: 10 }, { col: 'ULN', value: 41.2 }],
      [{ col: 'ULN', value: 5 }]
    ]);
    const [alt, crp] = o.panels.map((p) => refLines(p.option));
    assert.deepStrictEqual(plain(alt.map((d) => d.yAxis)), [10, 41.2]);
    assert.deepStrictEqual(plain(crp.map((d) => d.yAxis)), [5]);
  });
}

test('ref_lines: labelled with the column label, else its name; dashed, in their colour', () => {
  const { o } = build({ ref_lines: ['LLN', 'ULN'], ref_line_colors: { LLN: '#4DAF4A' } });
  const [lln, uln] = refLines(o.panels[0].option);
  assert.strictEqual(lln.label.formatter(), 'LLN');
  assert.strictEqual(uln.label.formatter(), 'Upper limit');
  assert.strictEqual(lln.lineStyle.type, 'dashed');
  assert.strictEqual(lln.lineStyle.color, '#4DAF4A');
  assert.strictEqual(uln.lineStyle.color, C.INK_DEFAULT.danger);
});

test('ref_lines: the value axis takes in a line beyond the data', () => {
  const { o } = build({ ref_lines: ['ULN'] }, ROWS.filter((r) => r.PARAM === 'CRP'));
  const y = o.panels[0].option.yAxis;
  assert.strictEqual(typeof y.max, 'function');
  assert.ok(y.max({ min: 1, max: 3 }) > 5);
});

test('ref_lines on a horizontal chart: lines across x', () => {
  const { o } = build({ type: 'pointrange', orientation: 'horizontal', ref_lines: ['ULN'] });
  const [uln] = refLines(o.panels[0].option);
  assert.ok(Math.abs(uln.xAxis - (40 * 2 + 42 * 3 + 5 * 2) / 7) < 1e-9);
  assert.strictEqual(uln.yAxis, undefined);
  assert.ok(typeof o.panels[0].option.xAxis.max === 'function');
});

test('ref_lines join the value_lines; without ref_lines the value_lines are as before', () => {
  const before = build({ value_lines: [{ value: 50, label: 'Cap' }] }).o.panels[0].option;
  const after = build({ value_lines: [{ value: 50, label: 'Cap' }], ref_lines: ['LLN'] }).o.panels[0].option;
  const typed = (opt) => markData(opt).filter((d) => !(typeof d.label.formatter === 'function'));
  assert.deepStrictEqual(plain(typed(after)), plain(typed(before)));
  assert.deepStrictEqual(plain(refLines(after).map((d) => d.yAxis)), [10]);
  assert.deepStrictEqual(plain(refLines(before)), []);
});

test('ref_lines draw nothing on a bar', () => {
  const { o } = build({ type: 'bar', func: 'mean', ref_lines: ['LLN'] });
  assert.deepStrictEqual(plain(refLines(o.panels[0].option)), []);
});
