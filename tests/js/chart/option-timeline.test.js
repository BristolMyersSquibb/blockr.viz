/* option-timeline.js: the ECharts option per panel, from a model. */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const { loadPure, plain, measure } = require('./load');

const C = loadPure();

const COLUMNS = [
  { name: 'T', class: 'string', label: 'Term' }, { name: 'SEV', class: 'string' },
  { name: 'ID', class: 'string' }, { name: 'S', class: 'number', label: 'Start' },
  { name: 'E', class: 'number' }, { name: 'V', class: 'string' }
];
const ROWS = [
  { T: 'Rash', SEV: 'MILD', ID: 'S01', S: 4, E: 9, V: 'Week 1' },
  { T: 'Nausea', SEV: 'SEVERE', ID: 'S02', S: 2, E: null, V: 'Week 2' },
  { T: 'Rash', SEV: 'SEVERE', ID: 'S02', S: 1, E: 3, V: 'Week 2' }
];
const BASE = { type: 'gantt', x: 'S', xend: 'E', y: 'T', drill: 'auto' };

// `derived` in a case is R's derived object.
/** The settings of `cfg` and R's derived, which `cfg` may carry. */
const settings = (cfg) => {
  const { derived = {}, ...config } = { ...BASE, ...cfg };
  return { c: C.model.settings(config, COLUMNS), derived };
};

const build = (cfg = {}, look = {}) => {
  const { c, derived } = settings(cfg);
  const m = C.model.timeline({ rows: ROWS, ix: new C.RowIndex(), columns: COLUMNS, cfg: c, derived });
  const o = C.option.timeline(m, { cfg: c, derived, columns: COLUMNS, ink: C.INK_DEFAULT, theme: null,
                                   measure, ...look });
  return { m, c, derived, o, opt: o.panels[0].option };
};

test('one custom series without colour, the lanes on an inverted category y', () => {
  const { o, opt } = build();
  assert.strictEqual(o.panels.length, 1);
  assert.strictEqual(opt.series.length, 1);
  assert.strictEqual(opt.series[0].type, 'custom');
  assert.deepStrictEqual(plain(opt.series[0].encode), { x: [0, 1], y: 2 });
  assert.deepStrictEqual(plain(opt.series[0].data.map((d) => d.value[3])), ['Rash', 'Nausea', 'Rash']);
  assert.deepStrictEqual(plain(opt.yAxis.data), ['Rash', 'Nausea']);
  assert.strictEqual(opt.yAxis.inverse, true);
  assert.strictEqual(opt.xAxis.type, 'value');
  assert.strictEqual(opt.xAxis.name, 'Start');
  assert.strictEqual(opt.backgroundColor, 'transparent');
  assert.deepStrictEqual(plain(opt.legend), { show: false });
  assert.deepStrictEqual(plain(opt.color), plain(C.BLOCKR_PALETTE));
});

test('a series per colour level; a board scale colours the levels', () => {
  const { opt } = build({ color: 'SEV' });
  assert.deepStrictEqual(plain(opt.series.map((s) => [s.name, s.data.length])),
                         [['MILD', 1], ['SEVERE', 2]]);
  assert.deepStrictEqual(plain(opt.legend), { show: false, data: ['MILD', 'SEVERE'] });
  const scales = { var: 'SEV', color: { SEVERE: '#aa0000' } };
  const scaled = build({ color: 'SEV', derived: { scales } });
  assert.deepStrictEqual(plain(scaled.opt.color), ['#0072B2', '#aa0000']);
  const legend = C.option.timelineLegend(scaled.m, scaled.c, scaled.derived);
  assert.deepStrictEqual(plain(legend), { col: 'SEV', items: [
    { name: 'MILD', color: '#0072B2' }, { name: 'SEVERE', color: '#aa0000' }] });
  const plain0 = build();
  assert.strictEqual(C.option.timelineLegend(plain0.m, plain0.c, plain0.derived), null);
});

test('panel height: 28 px a lane plus 80, at least 200, capped', () => {
  assert.strictEqual(build().o.panels[0].height, '200px');
  const rows = Array.from({ length: 300 }, (_, i) => ({ T: 'L' + i, S: i, E: i + 1 }));
  const { c: cfg, derived } = settings({});
  const m = C.model.timeline({ rows, ix: new C.RowIndex(), columns: COLUMNS, cfg, derived });
  const o = C.option.timeline(m, { cfg, derived, columns: COLUMNS, ink: C.INK_DEFAULT, theme: null, measure });
  assert.strictEqual(o.panels[0].height, (Math.min(C.PANEL_H_CAP, 300 * 28) + 80) + 'px');
});

test('the time axis is on top, so a tall chart shows it without scrolling', () => {
  const { opt } = build();
  assert.strictEqual(opt.xAxis.position, 'top');
  assert.strictEqual(opt.xAxis.nameLocation, 'middle');
});

test('the label gutter is measured, with lane counts in it', () => {
  // "Nausea" is 42 px at 7 px a character, plus 10 slack.
  assert.deepStrictEqual(plain(build().opt.grid), { left: 67, right: 10, top: 48, bottom: 20 });
  const { opt } = build({ show_n: 'axis' });
  assert.strictEqual(opt.yAxis.axisLabel.formatter('Rash'), 'Rash (N\u00a0=\u00a02)');
  assert.strictEqual(opt.grid.left, 7 * 'Nausea (N\u00a0=\u00a01)'.length + 10 + 15);
});

test('the tooltip: the lane, the interval and its length, the colour, extra fields', () => {
  const { opt } = build({ color: 'SEV', tooltip: ['ID'] });
  const tip = opt.tooltip.formatter;
  const bar = tip({ value: [4, 9, 0, 'Rash', 'MILD', '', '', 'Rash', ['S01']] });
  assert.match(bar, /<span>Rash<\/span>/);
  assert.match(bar, /Start<\/span><span class="vz-tt-value">4</);
  assert.match(bar, /E<\/span><span class="vz-tt-value">9 \(5\)</);
  assert.match(bar, /SEV<\/span><span class="vz-tt-value">MILD</);
  assert.match(bar, /ID<\/span><span class="vz-tt-value">S01</);
  // A single day names one date.
  const dot = tip({ value: [2, 2, 1, 'Nausea', '', '', '', 'Nausea', ['S02']] });
  assert.match(dot, /Start<\/span><span class="vz-tt-value">2</);
  assert.doesNotMatch(dot, /\(0\)/);
  // HTML in a value is escaped.
  assert.match(tip({ value: [1, 1, 0, '<b>', '', '', '', '', 0] }), /&lt;b&gt;/);
});

test('a categorical x names its categories in the tooltip', () => {
  const { opt } = build({ x: 'V', xend: null });
  assert.deepStrictEqual(plain(opt.xAxis.data), ['Week 1', 'Week 2']);
  assert.match(opt.tooltip.formatter({ value: [1, 1, 0, 'Rash', '', '', '', 'Rash', 0] }),
               /Week 2/);
});

test('drill off: no emphasis and no hand cursor; a theme drops the transparent background', () => {
  const { opt } = build({ drill: '' });
  assert.deepStrictEqual(plain(opt.series[0].emphasis), { disabled: true, scale: false });
  assert.strictEqual(opt.series[0].cursor, 'default');
  assert.strictEqual(build({}, { theme: 'dark' }).opt.backgroundColor, undefined);
});

test('the tooltip card takes the ink', () => {
  const ink = { ...C.INK_DEFAULT, raised: '#222222', text: '#eeeeee' };
  const { opt } = build({}, { ink });
  assert.strictEqual(opt.tooltip.backgroundColor, '#222222');
  assert.strictEqual(opt.tooltip.textStyle.color, '#eeeeee');
});

// -- D5 ------------------------------------------------------------------------

const timelinePatch = (cfg, filters, wasDimmed = false) => {
  const { c, derived } = settings(cfg);
  const m = C.model.timeline({ rows: ROWS, ix: new C.RowIndex(), columns: COLUMNS, cfg: c, derived });
  const lit = filters ? (keys, rows) => C.keys.markLit(keys, rows, filters) : null;
  return plain(C.option.timelinePatch(m, m.panels[0], c, lit, wasDimmed));
};
const barOpacity = (p) => p.series.map((s) => s.data.map((d) => [d.value[3], d.itemStyle.opacity]));

test('D5: a lane filter dims the other lanes; the colour is not a key', () => {
  const p = timelinePatch({ color: 'SEV' }, { T: ['Rash'] });
  assert.deepStrictEqual(barOpacity(p), [[['Rash', 1]], [['Nausea', 0.25], ['Rash', 1]]]);
  assert.strictEqual(p.dimmed, true);
  // A filter naming the colour too is a filter on a column the mark does
  // not carry: the event's own row decides.
  assert.deepStrictEqual(barOpacity(timelinePatch({ color: 'SEV' }, { T: ['Rash'], SEV: ['MILD'] })),
                         [[['Rash', 1]], [['Nausea', 0.25], ['Rash', 0.25]]]);
});

test('D5: a filter on another column lights the events holding it', () => {
  assert.deepStrictEqual(barOpacity(timelinePatch({ drill: 'ID' }, { ID: ['S02'] })),
                         [[['Rash', 0.25], ['Nausea', 1], ['Rash', 1]]]);
});

test('D5: no filter is an empty patch, unless bars were dimmed before', () => {
  assert.deepStrictEqual(timelinePatch({ color: 'SEV' }, null), { series: [{}, {}], dimmed: false });
  assert.deepStrictEqual(barOpacity(timelinePatch({}, null, true)),
                         [[['Rash', 1], ['Nausea', 1], ['Rash', 1]]]);
});

test('a Date x: a time axis, dates and days in the tooltip, limits and zoom on it', () => {
  const columns = [{ name: 'T', class: 'string' }, { name: 'S', class: 'date', label: 'Start' },
                   { name: 'E', class: 'date', label: 'End' }];
  const rows = [{ T: 'Rash', S: '2024-01-05', E: '2024-01-10' },
                { T: 'Fever', S: '2024-03-01', E: '2024-03-02' }];
  const cfg = C.model.settings({ ...BASE, x_limits: ['2024-01-01', '2024-02-01'] }, columns);
  const m = C.model.timeline({ rows, ix: new C.RowIndex(), columns, cfg, derived: {} });
  const opt = C.option.timeline(m, { cfg, derived: {}, columns, ink: C.INK_DEFAULT, theme: null,
                                     measure }).panels[0].option;
  assert.strictEqual(opt.xAxis.type, 'time');
  assert.strictEqual(opt.xAxis.data, undefined);
  const tip = opt.tooltip.formatter({ value: m.panels[0].marks[0] });
  assert.match(tip, /Start<\/span><span class="vz-tt-value">2024-01-05</);
  assert.match(tip, /End<\/span><span class="vz-tt-value">2024-01-10 \(5 days\)</);
  const d = C.zoomOption.decorate(opt, cfg);
  assert.deepStrictEqual(plain(d.roles), { xAxis: 'x', yAxis: null });
  assert.deepStrictEqual([d.option.xAxis.min, d.option.xAxis.max],
                         [Date.UTC(2024, 0, 1), Date.UTC(2024, 1, 1)]);
  assert.strictEqual(d.option.dataZoom[0].id, 'vz-zoom-x');
});

test('an open bar reads "ongoing" in the tooltip', () => {
  const { opt } = build();
  const tip = opt.tooltip.formatter({ value: [2, 9, 1, 'Nausea', '', '', '', 'Nausea', 0, 1] });
  assert.match(tip, /Start<\/span><span class="vz-tt-value">2</);
  assert.match(tip, /E<\/span><span class="vz-tt-value">ongoing</);
});

test('display: lanes print the display text, marks keep the value', () => {
  const { opt } = build({ y: 'ID', derived: { display: { ID: { S01: '1', S02: '2' } } } });
  assert.deepStrictEqual(plain(opt.yAxis.data).sort(), ['S01', 'S02']);
  assert.strictEqual(opt.yAxis.axisLabel.formatter('S02'), '2');
  const mark = opt.series[0].data.find((d) => d.value[3] === 'S01');
  assert.ok(mark);
  assert.match(opt.tooltip.formatter({ value: mark.value }), />1</);
});
