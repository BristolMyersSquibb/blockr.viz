/* option-individual.js, option-points.js and option-band.js: the
 * ECharts option per panel of a scatter, line and band, the slot state it
 * carries, the legend chips and the highlight patch (D5). */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const { loadPure, plain, measure } = require('./load');

const C = loadPure({ roles: true });

const cat = (name, extra) => ({ name, class: 'string', ...extra });
const num = (name, extra) => ({ name, class: 'number', ...extra });
const COLUMNS = [cat('ID'), cat('ARM', { label: 'Arm' }), cat('SEX'), cat('VIS', { levels: ['Base', 'W2'] }),
                 num('DAY', { label: 'Study Day' }), num('VAL'), num('LO'), num('HI')];
const ROWS = [
  { ID: 'S01', ARM: 'B', SEX: 'M', VIS: 'Base', DAY: 1, VAL: 3, LO: 2, HI: 4 },
  { ID: 'S01', ARM: 'B', SEX: 'M', VIS: 'W2', DAY: 14, VAL: 5, LO: 4, HI: 6 },
  { ID: 'S02', ARM: 'A', SEX: 'F', VIS: 'Base', DAY: 2, VAL: 7, LO: 6, HI: 8 },
  { ID: 'S02', ARM: 'A', SEX: 'F', VIS: 'W2', DAY: 15, VAL: 9, LO: null, HI: 10 }
];
const BASE = { type: 'scatter', x: 'DAY', y: 'VAL', drill: 'auto' };

// `derived` is what R computes beside the config: the band, the smoother.
const build = (cfg, look = {}, derived = {}) => {
  const c = C.model.settings({ ...BASE, ...cfg }, COLUMNS);
  const m = C.model.individual({ rows: ROWS, ix: new C.RowIndex(), columns: COLUMNS, cfg: c, derived });
  const o = C.option.individual(m, { cfg: c, derived, columns: COLUMNS, ink: C.INK_DEFAULT, theme: null,
                                     measure, widths: [600, 600, 600], ...look });
  return { m, o, c, po: o.panels[0], opt: o.panels[0].option };
};
const types = (opt) => plain(opt.series.map((s) => [s.type, s.name == null ? null : s.name]));

test('a scatter: a series per level, titled axes, the brush armed', () => {
  const { po, opt } = build({ color: 'ARM' });
  assert.deepStrictEqual(types(opt), [['scatter', 'A'], ['scatter', 'B']]);
  assert.strictEqual(opt.xAxis.name, 'Study Day');
  assert.strictEqual(opt.yAxis.name, 'VAL');
  assert.strictEqual(opt.series[0].symbolSize, 6);
  assert.deepStrictEqual(plain(opt.toolbox.feature), { brush: { type: ['rect', 'lineX', 'clear'] } });
  assert.strictEqual(opt.brush.yAxisIndex, 0);
  assert.strictEqual(po.brushable, true);
  assert.strictEqual(po.focus, null);
  assert.strictEqual(po.height, '378px');
});

test('a scatter with series is clicked, not brushed', () => {
  const { po, opt } = build({ series: 'ID' });
  assert.strictEqual(po.brushable, false);
  assert.strictEqual(opt.toolbox, undefined);
});

test('a crowd of lines: the veil\'s axes and the hover overlay; one line has neither', () => {
  const { po, opt } = build({ type: 'line', series: 'ID', connect: 'step_end' });
  // One line per series: hover promotes the nearest line over a veil.
  assert.deepStrictEqual(types(opt), [['line', 'S01'], ['line', 'S02'], ['custom', null],
                                      ['line', '__focus__'], ['scatter', '__focus_dots__']]);
  assert.strictEqual(opt.series[0].step, 'end');
  assert.strictEqual(opt.series[0].smooth, undefined);
  assert.strictEqual(opt.xAxis.length, 2);
  assert.strictEqual(opt.xAxis[1].show, false);
  assert.strictEqual(opt.tooltip.axisPointer.type, 'none');
  // The drag zoom is zoom.js's: no toolbox.
  assert.strictEqual(opt.toolbox, undefined);
  assert.strictEqual(po.focus.series, opt.series);
  assert.strictEqual(po.focus.stepMode, 'end');
  // A colour split, or one line: no overlay, hover draws nothing.
  for (const cfg of [{ type: 'line', color: 'ARM' }, { type: 'line' }]) {
    const one = build(cfg);
    assert.strictEqual(one.po.focus, null);
    assert.ok(!Array.isArray(one.opt.xAxis), 'one x axis');
    assert.ok(one.opt.series.every((x) => x.id == null));
  }
});

test('layout changes snap: no update animation, the first draw keeps its own', () => {
  for (const type of ['line', 'scatter']) {
    const { opt } = build({ type });
    assert.strictEqual(opt.animationDurationUpdate, 0);
    assert.notStrictEqual(opt.animation, false);
    assert.strictEqual(opt.animationDuration, undefined);
  }
});

test('the line tooltip follows the hovered line, and says nothing away from every line', () => {
  const { po, opt } = build({ type: 'line', series: 'ID' });
  const ps = [{ seriesType: 'line', seriesIndex: 0, seriesName: 'S01', value: [1, 3], color: '#111111' },
              { seriesType: 'line', seriesIndex: 1, seriesName: 'S02', value: [1, 7], color: '#222222' }];
  assert.strictEqual(opt.tooltip.formatter(ps), '');
  po.hover.si = 1;
  const html = opt.tooltip.formatter(ps);
  assert.match(html, /Study Day: 1/);
  assert.match(html, /S02/);
  assert.doesNotMatch(html, /S01/);
});

test('a colour-split line card lists every level at the cursor\'s x, highest first', () => {
  const { po, opt } = build({ type: 'line', color: 'ARM' });
  const ps = [{ seriesType: 'line', seriesIndex: 0, seriesName: 'A', value: [1, 3], color: '#111111' },
              { seriesType: 'line', seriesIndex: 1, seriesName: 'B', value: [1, 7], color: '#222222' }];
  // No line is picked on a colour split: the card does not depend on the
  // cursor's distance to a line.
  assert.strictEqual(po.focus, null);
  const html = opt.tooltip.formatter(ps);
  assert.match(html, /B<\/span>.*A<\/span>/);
  assert.doesNotMatch(html, /is-hit|is-dim|Arm B/);
  // No crosshair: the pointer is invisible.
  assert.strictEqual(opt.tooltip.axisPointer.type, 'none');
});

test('a crowd of lines (one per series) names only the line under the cursor', () => {
  const { po, opt } = build({ type: 'line', series: 'ID' });
  const ps = [{ seriesType: 'line', seriesIndex: 0, seriesName: 'S1', value: [1, 3], color: '#111111' },
              { seriesType: 'line', seriesIndex: 1, seriesName: 'S2', value: [1, 7], color: '#222222' }];
  assert.strictEqual(opt.tooltip.formatter(ps), '');
  po.hover.si = 0;
  const html = opt.tooltip.formatter(ps);
  assert.match(html, /S1/);
  assert.doesNotMatch(html, /S2/);
});

test('the point tooltip: the level, x and y by title, then the tooltip fields', () => {
  const { opt } = build({ color: 'ARM', tooltip: ['SEX'] });
  const html = opt.tooltip.formatter({ seriesName: 'A', value: [2, 7, 'F'], color: '#123456' });
  for (const s of ['A', 'Study Day', '>2<', 'VAL', '>7<', 'Arm', 'SEX', '>F<']) {
    assert.ok(html.includes(s), `${s} in ${html}`);
  }
});

test('error bars in data order, the smoother from R\'s series of the panel', () => {
  const smoother = { F: { __all__: { x: [0, 10, 20], y: [1, 2, 3] } },
                            M: { __all__: { x: [0, 10], y: [5, NaN] } } };
  const { o } = build({ facet: 'SEX', ymin: ['LO'], ymax: ['HI'], smoother: 'lm' }, {}, { smoother });
  const [f, m] = o.panels.map((p) => p.option);
  assert.deepStrictEqual(types(f), [['scatter', null], ['line', 'fit'], ['custom', 'errbar']]);
  assert.deepStrictEqual(plain(f.series[1].data), [[0, 1], [10, 2], [20, 3]]);
  // A row without LO has no bar.
  assert.deepStrictEqual(plain(f.series[2].data), [[2, 6, 8]]);
  // M's fit has one finite point: no line.
  assert.deepStrictEqual(types(m), [['scatter', null], ['custom', 'errbar']]);
});

test('the identity line: one rounded domain on both axes, on the markLine', () => {
  const { opt } = build({ identity_line: true });
  assert.strictEqual(opt.xAxis.min, 0);
  assert.strictEqual(opt.xAxis.max, 16);
  assert.strictEqual(opt.yAxis.min, 0);
  assert.strictEqual(opt.yAxis.max, 16);
  const d = opt.series[0].markLine.data;
  assert.deepStrictEqual(plain(d[d.length - 1].map((e) => e.coord)), [[0, 0], [16, 16]]);
  // Not on a line chart.
  assert.strictEqual(build({ type: 'line', identity_line: true }).opt.xAxis.min, undefined);
});

test('a shift plot faceted by a column the data lacks keeps its fits and identity line', () => {
  // R fits per colour level and leaves the missing facet out.
  const smoother = { A: { x: [0, 10], y: [1, 2] }, B: { x: [0, 10], y: [3, 4] } };
  const { opt } = build({ color: 'ARM', series: 'ARM', facet: 'Subgroup', smoother: 'lm',
                          identity_line: true }, {}, { smoother });
  assert.deepStrictEqual(types(opt), [['scatter', 'A'], ['line', 'A'], ['scatter', 'B'], ['line', 'B']]);
  assert.strictEqual(opt.series[0].data.length, 2);
  const d = opt.series[0].markLine.data;
  assert.deepStrictEqual(plain(d[d.length - 1].map((e) => e.coord)), [[0, 0], [16, 16]]);
});

test('point_opacity: the points drawn at it, the brush fading from it', () => {
  const { opt } = build({ color: 'ARM', point_opacity: 0.4 });
  assert.deepStrictEqual(plain(opt.series.map((s) => [s.symbol, s.itemStyle.opacity])),
                         [['circle', 0.4], ['circle', 0.4]]);
  // The default is what ECharts draws without an opacity.
  assert.strictEqual(build({}).c.point_opacity, C.POINT_OPACITY);
  assert.strictEqual(build({}).opt.series[0].itemStyle.opacity, undefined);
  assert.strictEqual(build({ point_opacity: 1 }).opt.series[0].itemStyle.opacity, 1);
  assert.strictEqual(build({ point_opacity: 0.4, drill_target: 'b' }).opt.brush.outOfBrush.opacity, 0.1);
  // Not on a line: its dots stay.
  const line = build({ type: 'line', point_opacity: 0 }).opt.series[0];
  assert.strictEqual(line.symbol, 'circle');
  assert.strictEqual(line.itemStyle.opacity, undefined);
});

test('point_opacity 0 on a shift plot: no points, the fits, identity line, axes and legend as at 1', () => {
  const smoother = { A: { x: [0, 10], y: [1, 2] }, B: { x: [0, 10], y: [3, 4] } };
  const shift = (point_opacity) => build({ color: 'ARM', series: 'ARM', smoother: 'lm',
    identity_line: true, point_opacity }, {}, { smoother });
  const at0 = shift(0), at1 = shift(1);
  const of = (b, type) => b.opt.series.filter((s) => s.type === type);
  assert.deepStrictEqual(plain(of(at1, 'scatter').map((s) => s.symbol)), ['circle', 'circle']);
  assert.deepStrictEqual(plain(of(at0, 'scatter').map((s) => s.symbol)), ['none', 'none']);
  assert.strictEqual(of(at0, 'line').length, 2);
  assert.deepStrictEqual(plain(of(at0, 'line')), plain(of(at1, 'line')));
  // The points' data stays, which the axes are ranged on.
  assert.deepStrictEqual(plain(of(at0, 'scatter').map((s) => s.data)),
                         plain(of(at1, 'scatter').map((s) => s.data)));
  const diagonal = (b) => plain(b.opt.series[0].markLine.data.at(-1).map((e) => e.coord));
  assert.deepStrictEqual(diagonal(at0), [[0, 0], [16, 16]]);
  assert.deepStrictEqual(diagonal(at0), diagonal(at1));
  for (const ax of ['xAxis', 'yAxis']) {
    assert.deepStrictEqual([at0.opt[ax].min, at0.opt[ax].max], [at1.opt[ax].min, at1.opt[ax].max]);
  }
  assert.deepStrictEqual(plain(C.option.individualLegend(at0.m)), plain(C.option.individualLegend(at1.m)));
  // A shape column's markers go too.
  const shaped = build({ shape: 'SEX', point_opacity: 0 });
  assert.strictEqual(shaped.opt.series[0].symbol, 'none');
});

test('helper lines on x and y share the markLine of the first series', () => {
  const { opt } = build({ x_lines: [{ value: 5, label: null }],
                       value_lines: [{ value: 4, label: null }, { value: 8, label: null }] });
  const d = plain(opt.series[0].markLine.data);
  assert.deepStrictEqual(d.map((e) => e.xAxis ?? e.yAxis), [5, 4, 8]);
});

test('categorical x: the labels fit the panel width; turned labels grow the canvas', () => {
  const wide = build({ type: 'line', x: 'VIS', series: 'ID' });
  assert.deepStrictEqual(plain(wide.opt.xAxis[0].data), ['Base', 'W2']);
  assert.strictEqual(wide.po.xFit.inset, 71);
  assert.strictEqual(wide.po.height, '378px');
  const narrow = build({ type: 'line', x: 'VIS', series: 'ID' }, { widths: [100] });
  assert.ok(narrow.po.panelH > 378);
  assert.strictEqual(narrow.opt.xAxis[0].axisLabel.rotate, 90);
});

const BAND = {
  __all__: {
    A: { x: [0, 10, 20], center: [5, 6, 7], lo: [4, 5, 6], hi: [6, 7, 8], olo: [3, 4, 5],
         ohi: [7, 8, 9], out_x: [10], out_y: [12] },
    B: { x: [0, 10, 20], center: [1, 2, null], lo: [0, null, 1], hi: [2, 3, 2] }
  }
};

test('a coloured band: per level a hidden ribbon, a halo and the centre line', () => {
  const { po, opt } = build({ type: 'band', color: 'ARM' }, {}, { band: { series: BAND } });
  // B's ribbon breaks at the missing lo into runs of one: no ribbon.
  assert.deepStrictEqual(types(opt), [['custom', 'A'], ['line', 'A'], ['line', 'A'],
                                      ['line', 'B'], ['line', 'B']]);
  assert.deepStrictEqual(plain(opt.series[0].data), []);
  assert.deepStrictEqual(plain(po.band.centerIdx), { A: 2, B: 4 });
  assert.deepStrictEqual(plain(po.band.ribbonIdx), { A: { idx: 0, item: [0, 6] } });
  assert.strictEqual(po.band.total, 5);
  assert.strictEqual(opt.tooltip.trigger, 'item');
  assert.strictEqual(po.brushable, false);
});

test('one band level: the outer ribbon, the outliers, a y axis fitted to them', () => {
  const band_series = { __all__: { A: BAND.__all__.A } };
  const { po, opt } = build({ type: 'band', color: 'ARM', box_points: 'outliers' }, {}, { band: { series: band_series } });
  assert.deepStrictEqual(types(opt).map((t) => t[0]), ['custom', 'custom', 'scatter', 'line', 'line']);
  assert.strictEqual(po.band, null);
  assert.ok(opt.yAxis.max >= 12);
});

test('band reference limits: inside the frame, or pinned to its edge', () => {
  const band_series = { __all__: { __all__: BAND.__all__.A } };
  const refs = { hi: { col: 'HI', value: 8.5, lo: 8, hi: 9, n_distinct: 2 },
                 lo: { col: 'LO', value: -50, lo: -50, hi: -50, n_distinct: 1 } };
  const { opt } = build({ type: 'band' }, {}, { band: { series: band_series, refs } });
  const ml = opt.series.find((s) => s.markLine).markLine.data;
  assert.deepStrictEqual(plain(ml.map((d) => d.label.formatter)), ['HI 8.5 (8–9)', 'LO -50 ↓ off scale']);
  assert.strictEqual(ml[1].yAxis, opt.yAxis.min);
});

test('a band reads its facet panel\'s own series', () => {
  const band_series = { F: { __all__: BAND.__all__.A }, M: { __all__: BAND.__all__.B } };
  const { o } = build({ type: 'band', facet: 'SEX' }, {}, { band: { series: band_series } });
  const centre = (p) => p.option.series[p.option.series.length - 1].data[0];
  assert.deepStrictEqual(plain(o.panels.map(centre)), [[0, 5], [0, 1]]);
});

test('the legend: the colour levels; by colour value with a separate series', () => {
  assert.deepStrictEqual(plain(C.option.individualLegend(build({ color: 'ARM' }).m)).items.map((i) => i.name),
                         ['A', 'B']);
  const { m, opt } = build({ series: 'ID', color: 'ARM' });
  assert.deepStrictEqual(plain(C.option.individualLegend(m).items.map((i) => i.name)), ['A', 'B']);
  // An empty series per chip, for the legend to bind to.
  assert.deepStrictEqual(types(opt).slice(-2), [['scatter', 'A'], ['scatter', 'B']]);
  assert.strictEqual(C.option.individualLegend(build({ series: 'ID' }).m), null);
});

test('drill off: no emphasis, no hand cursor; a theme drops the transparent background', () => {
  const { opt } = build({ drill: null });
  assert.strictEqual(opt.series[0].cursor, 'default');
  assert.strictEqual(opt.backgroundColor, 'transparent');
  assert.strictEqual(build({}, { theme: 'dark' }).opt.backgroundColor, undefined);
});

// -- Highlight (D5) ----------------------------------------------------------

const patch = (cfg, filters, wasDimmed = false, derived = {}) => {
  const { m, opt } = build(cfg, {}, derived);
  const lit = filters ? (keys, rows) => C.keys.markLit(keys, rows, filters) : null;
  return plain(C.option.individualPatch(m, m.panels[0], opt.series, lit, wasDimmed, filters));
};

test('D5: no filter is an empty patch, unless something was dimmed', () => {
  assert.deepStrictEqual(patch({ type: 'line', series: 'ID' }, null),
                         { series: [{}, {}, {}, {}, {}], dimmed: false });
  const undo = patch({ type: 'line', series: 'ID' }, null, true);
  assert.deepStrictEqual(undo.series[0], { lineStyle: { opacity: 1, width: 1.4 }, itemStyle: { opacity: 1 } });
});

test('D5: a filter on the series fades the other lines and widens its own', () => {
  const p = patch({ type: 'line', series: 'ID' }, { ID: ['S02'] });
  assert.deepStrictEqual(p.series.slice(0, 2), [
    { lineStyle: { opacity: 0.25, width: 1.4 }, itemStyle: { opacity: 0.25 } },
    { lineStyle: { opacity: 1, width: 2.4 }, itemStyle: { opacity: 1 } }]);
  assert.strictEqual(p.dimmed, true);
});

test('D5: a filter on a column the points do not carry lights each point by its row', () => {
  const p = patch({ color: 'ARM' }, { ID: ['S02'] });
  const faded = { opacity: 0.2, borderColor: 'transparent', borderWidth: 0 };
  assert.deepStrictEqual(p.series[1], { data: [{ value: [1, 3], itemStyle: faded },
                                               { value: [14, 5], itemStyle: faded }],
                                        itemStyle: { opacity: 0.8 } });
  // A selected point is outlined in the text ink.
  assert.deepStrictEqual(p.series[0].data[0].itemStyle,
                         { opacity: 0.8, borderColor: C.INK_DEFAULT.text, borderWidth: 1.5 });
  // A filter on the colour lights whole series, the points plain again.
  const q = patch({ color: 'ARM' }, { ARM: ['A'] });
  assert.deepStrictEqual(q.series[1], { data: [[1, 3], [14, 5]], itemStyle: faded });
});

test('D5: a scatter fades from point_opacity, and its selected points are at it', () => {
  const ops = (p) => p.series.map((s) => [s.itemStyle.opacity,
    ...s.data.map((d) => (d.itemStyle ? d.itemStyle.opacity : null))]);
  const cfg = { color: 'ARM', point_opacity: 0.4 };
  // By row, by level, and undone.
  assert.deepStrictEqual(ops(patch(cfg, { ID: ['S02'] })), [[0.4, 0.4, 0.4], [0.4, 0.1, 0.1]]);
  assert.deepStrictEqual(ops(patch(cfg, { ARM: ['A'] })), [[0.4, null, null], [0.1, null, null]]);
  assert.deepStrictEqual(ops(patch(cfg, null, true)), [[0.4, null, null], [0.4, null, null]]);
  // Hidden points stay hidden: the patch sets no symbol.
  const hidden = patch({ color: 'ARM', point_opacity: 0 }, { ID: ['S02'] });
  assert.deepStrictEqual(ops(hidden), [[0, 0, 0], [0, 0, 0]]);
  assert.ok(hidden.series.every((s) => !('symbol' in s) && s.data.every((d) => !('symbol' in d))));
});

test('D5: a band level dims with its halo and ribbon', () => {
  const p = patch({ type: 'band', color: 'ARM' }, { ARM: ['A'] }, false, { band: { series: BAND } });
  assert.deepStrictEqual(p.series.map((s) => (s.lineStyle || s.itemStyle).opacity),
                         [1, 1, 1, 0.25, 0.25]);
});

test('a Date x is a time axis: ISO dates placed in ms, the tooltip names the month', () => {
  const columns = [{ name: 'MONTH', class: 'date' }, num('VAL'), cat('G')];
  const rows = ['2020-01-01', '2020-02-01', '2020-03-01'].flatMap((d, i) =>
    [{ MONTH: d, VAL: i, G: 'a' }, { MONTH: d, VAL: i + 5, G: 'b' }]);
  const derived = {};
  const c = C.model.settings({ type: 'line', x: 'MONTH', y: 'VAL', color: 'G' }, columns);
  const m = C.model.individual({ rows, ix: new C.RowIndex(), columns, cfg: c, derived });
  assert.strictEqual(m.x.type, 'time');
  assert.strictEqual(m.x.period, 'month');
  const o = C.option.individual(m, { cfg: c, derived, columns, ink: C.INK_DEFAULT, theme: null,
                                     measure, widths: [600] });
  const opt = o.panels[0].option;
  assert.strictEqual(opt.useUTC, true);
  assert.strictEqual(opt.xAxis.type, 'time');
  assert.deepStrictEqual(plain(opt.series[0].data[0]), [Date.UTC(2020, 0, 1), 0]);
  // Three points on a 600 px card are far apart: dots.
  assert.strictEqual(opt.series[0].showSymbol, true);
  const html = opt.tooltip.formatter([{ seriesType: 'line', seriesIndex: 1, seriesName: 'b',
                                        value: [Date.UTC(2020, 1, 1), 6], color: '#222222' }]);
  assert.match(html, /Feb 2020/);
});

test('a quarterly line over ten years on a 650 px card has no dots', () => {
  const columns = [{ name: 'D', class: 'date' }, num('VAL')];
  const rows = (n) => Array.from({ length: n }, (_, i) =>
    ({ D: new Date(Date.UTC(2015, 3 * i, 1)).toISOString().slice(0, 10), VAL: i }));
  const derived = {};
  const c = C.model.settings({ type: 'line', x: 'D', y: 'VAL' }, columns);
  const dots = (n) => {
    const r = rows(n);
    const m = C.model.individual({ rows: r, ix: new C.RowIndex(), columns, cfg: c, derived });
    return C.option.individual(m, { cfg: c, derived, columns, ink: C.INK_DEFAULT, theme: null,
                                    measure, widths: [650] }).panels[0].option.series[0].showSymbol;
  };
  // about 16 px apart: the 9 px dots would cover most of the line
  assert.strictEqual(dots(42), false);
  // twelve quarters, about 55 px apart: dots
  assert.strictEqual(dots(12), true);
});

test('a dense line has no dots; a gantt keeps a Date x a category', () => {
  const columns = [{ name: 'D', class: 'date' }, num('VAL')];
  const rows = Array.from({ length: 200 }, (_, i) =>
    ({ D: new Date(Date.UTC(2000, 0, 1 + i)).toISOString().slice(0, 10), VAL: i }));
  const derived = {};
  const c = C.model.settings({ type: 'line', x: 'D', y: 'VAL' }, columns);
  const m = C.model.individual({ rows, ix: new C.RowIndex(), columns, cfg: c, derived });
  const o = C.option.individual(m, { cfg: c, derived, columns, ink: C.INK_DEFAULT, theme: null,
                                     measure, widths: [600] });
  assert.strictEqual(o.panels[0].option.series[0].showSymbol, false);
  assert.strictEqual(m.x.period, 'day');
  assert.strictEqual(C.axes.axisTypeFor(columns, rows, 'D'), 'category');
});

// -- ymin/ymax bands, linetype, x_ranges, direct labels, area -----------------

test('a line with two intervals draws two grey bands under the line', () => {
  const { opt } = build({ type: 'line', ymin: ['LO', 'LO'], ymax: ['HI', 'HI'] });
  const bands = opt.series.filter((s) => s.type === 'custom' && s.z === 1);
  assert.strictEqual(bands.length, 2);
  assert.strictEqual(bands[0].itemStyle.color, C.INK_DEFAULT.muted);
  // a scatter keeps error bars
  const sc = build({ ymin: ['LO'], ymax: ['HI'] }).opt;
  assert.ok(sc.series.some((s) => s.type === 'custom' && s.name === 'errbar'));
});

test('a linetype cuts a line into segments, the later levels dashed', () => {
  const { opt } = build({ type: 'line', linetype: 'VIS' });
  const segs = opt.series.filter((s) => /^__seg_/.test(s.id || ''));
  assert.strictEqual(segs.length, 2);
  assert.strictEqual(segs[0].lineStyle.type, undefined);
  assert.ok(Array.isArray(segs[1].lineStyle.type));
});

test('x_ranges shade x, direct labels name the lines and make room', () => {
  const { opt } = build({ type: 'line', color: 'ARM', legend: 'marks',
                          x_ranges: { 'Run-in': [{ value: 0, label: null }, { value: 5, label: null }] } });
  const host = opt.series.find((s) => s.markArea);
  assert.deepStrictEqual(plain(host.markArea.data[0]), [{ name: 'Run-in', xAxis: 0 }, { xAxis: 5 }]);
  assert.ok(opt.series.filter((s) => s.endLabel && s.endLabel.show).length >= 2);
  assert.ok(opt.grid.right > 5);
});

test('x_ranges and y_ranges: one name shades where both meet, an open end runs to the edge', () => {
  const L = (a, b) => [{ value: a, label: null }, { value: b, label: null }];
  const { opt } = build({ x: 'DAY', y: 'VAL', x_ranges: { Q: L(10, null), Early: L(null, 3) },
                          y_ranges: { Q: L(6, null), Low: L(0, 2) } });
  const host = opt.series.find((s) => s.markArea);
  assert.deepStrictEqual(plain(host.markArea.data), [
    [{ name: 'Q', xAxis: 10, yAxis: 6, label: { position: 'insideTopRight' } }, {}],
    [{ name: 'Early' }, { xAxis: 3 }],
    [{ name: 'Low', yAxis: 0 }, { yAxis: 2 }]
  ]);
  // On a log y a start at or below zero sits on the floor; an end there drops the shade.
  const log = build({ x: 'DAY', y: 'VAL', y_transform: 'log10',
                      y_ranges: { Low: L(0, 4), Gone: L(1, -1) } }).opt;
  const d = log.series.find((s) => s.markArea).markArea.data;
  assert.strictEqual(d.length, 1);
  assert.ok(d[0][0].yAxis > 0 && d[0][1].yAxis === 4);
});

test('an area fills and stacks a colour split, from zero, without dots', () => {
  const { opt } = build({ type: 'area', color: 'ARM' });
  const areas = opt.series.filter((s) => s.areaStyle);
  assert.strictEqual(areas.length, 2);
  assert.ok(areas.every((s) => s.stack === 'area' && s.showSymbol === false));
  assert.strictEqual(typeof opt.yAxis.min, 'function');
  const dodge = build({ type: 'area', color: 'ARM', position: 'dodge' }).opt;
  assert.ok(dodge.series.filter((s) => s.areaStyle).every((s) => !s.stack));
});

test('x_lines on a Date x: placed as dates, labelled by name or by the date', () => {
  const columns = [{ name: 'DAY', class: 'date' }, num('VAL')];
  const rows = ['2026-10-14', '2026-10-21', '2026-10-28'].map((d, i) => ({ DAY: d, VAL: i }));
  const derived = {};
  const c = C.model.settings({
    type: 'line', x: 'DAY', y: 'VAL',
    x_lines: [{ value: '2026-10-21', label: 'Listed' }, { value: '2026-10-27', label: null },
              { value: 'junk', label: null }],
    x_ranges: { Up: [{ value: '2026-10-21', label: null }, { value: '2026-10-28', label: null }] }
  }, columns);
  const m = C.model.individual({ rows, ix: new C.RowIndex(), columns, cfg: c, derived });
  const o = C.option.individual(m, { cfg: c, derived, columns, ink: C.INK_DEFAULT, theme: null,
                                     measure, widths: [600] });
  const ml = o.panels[0].option.series[0].markLine.data;
  // Junk draws nothing.
  assert.deepStrictEqual(plain(ml.map((d) => d.xAxis)), [Date.UTC(2026, 9, 21), Date.UTC(2026, 9, 27)]);
  assert.deepStrictEqual(plain(ml.map((d) => d.label.formatter)), ['Listed', '2026-10-27']);
  const ma = o.panels[0].option.series[0].markArea.data;
  assert.deepStrictEqual(plain(ma[0].map((d) => d.xAxis)), [Date.UTC(2026, 9, 21), Date.UTC(2026, 9, 28)]);
});

test('x_lines on a category x: on the category it names', () => {
  const { opt } = build({ type: 'line', x: 'VIS', x_lines: [{ value: 'W2', label: 'Dose' }, { value: 'W9', label: null }] });
  assert.deepStrictEqual(plain(opt.series[0].markLine.data.map((d) => [d.xAxis, d.label.formatter])),
                         [['W2', 'Dose']]);
});

test('connect: straight, monotone and the three steps reach the line series', () => {
  const want = { straight: [undefined, undefined], monotone: [undefined, true],
                 step_start: ['start', undefined], step_middle: ['middle', undefined],
                 step_end: ['end', undefined] };
  for (const [connect, [step, smooth]] of Object.entries(want)) {
    const { opt } = build({ type: 'line', series: 'ID', connect });
    assert.strictEqual(opt.series[0].step, step, connect + ' step');
    assert.strictEqual(Boolean(opt.series[0].smooth), Boolean(smooth), connect + ' smooth');
  }
  // A scatter draws no line, whatever connect says.
  assert.strictEqual(build({ connect: 'step_start' }).opt.series[0].step, undefined);
});
