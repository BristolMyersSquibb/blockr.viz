/* Panel scales by drawn axis: "free_x", "free_y" or "free" fit that axis to each
 * panel's data. A free category axis lists only the panel's own categories, in
 * a wrap and in a grid, so a waterfall of subjects by arm has no empty slots. */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const h = require('../harness');
const { F, BASE } = require('../cases');

// One bar per subject, sorted by value: a waterfall plot.
const WATERFALL = { ...BASE, type: 'bar', category: 'USUBJID', value: 'AVAL', func: 'mean',
                    sort_by: 'value', orientation: 'vertical', facet: 'ARM' };

// The rows' subjects per panel key ("ARM" or "SEX\0ARM").
const own = (grid) => {
  const out = new Map();
  F.data.ARM.forEach((arm, i) => {
    const k = grid ? [F.data.SEX[i], arm] : [arm];
    const key = k.map((v) => (v == null ? '' : String(v))).join('|');
    if (!out.has(key)) out.set(key, new Set());
    out.get(key).add(F.data.USUBJID[i] == null ? '' : String(F.data.USUBJID[i]));
  });
  return out;
};

// Per panel: its subjects on x and the shared y domain patched in, as "min:max" or null.
const panels = (cfg) => {
  const r = h.draw({ ...WATERFALL, ...cfg }, F.data, F.columns, { width: 900, keepOpen: true });
  try {
    assert.strictEqual(r.error, null);
    return JSON.parse(JSON.stringify(r.block._slots.filter((s) => s && s.chart).map((s) => {
      const patch = s.chart.log.filter((e) => e.op === 'setOption' && e.option && e.option.yAxis &&
        e.option.yAxis[0] && e.option.yAxis[0].min != null && Object.keys(e.option).length === 1);
      const last = patch[patch.length - 1];
      return { cats: s.chart.getOption().xAxis[0].data.map(String),
               y: last ? last.option.yAxis[0].min + ':' + last.option.yAxis[0].max : null };
    })));
  } finally {
    r.env.close();
  }
};

const nAll = new Set(F.data.USUBJID.map((v) => (v == null ? '' : String(v)))).size;
const sizes = (grid) => [...own(grid).values()].map((s) => s.size).sort();

test('wrap, fixed: every panel lists every subject on one shared y', () => {
  const p = panels({ facet_scales: 'fixed' });
  assert.ok(p.every((x) => x.cats.length === nAll));
  assert.strictEqual(new Set(p.map((x) => x.y)).size, 1);
  assert.ok(p[0].y !== null);
});

test('wrap, free_x: each panel lists its own subjects on one shared y', () => {
  const p = panels({ facet_scales: 'free_x' });
  assert.deepStrictEqual(p.map((x) => x.cats.length).sort(), sizes(false));
  assert.strictEqual(new Set(p.map((x) => x.y)).size, 1);
  assert.ok(p[0].y !== null);
});

test('wrap, free_y on a bar frees y only: every panel lists every subject', () => {
  const p = panels({ facet_scales: 'free_y' });
  assert.ok(p.every((x) => x.cats.length === nAll));
  assert.ok(p.every((x) => x.y === null));
});

test('wrap, free: own subjects and own y', () => {
  const p = panels({ facet_scales: 'free' });
  assert.deepStrictEqual(p.map((x) => x.cats.length).sort(), sizes(false));
  assert.ok(p.every((x) => x.y === null));
});

test('grid, free_x: each panel lists its own subjects, y shared across all panels', () => {
  const p = panels({ facet_row: 'SEX', facet_scales: 'free_x' });
  assert.deepStrictEqual(p.map((x) => x.cats.length).sort(), sizes(true));
  assert.strictEqual(new Set(p.map((x) => x.y)).size, 1);
});

test('grid, free: own subjects and own y on every panel', () => {
  const p = panels({ facet_row: 'SEX', facet_scales: 'free' });
  assert.deepStrictEqual(p.map((x) => x.cats.length).sort(), sizes(true));
  assert.ok(p.every((x) => x.y === null));
});

// A shift plot: baseline against value with the identity line, in a grid.
const SHIFT = { ...BASE, type: 'scatter', x: 'LO', y: 'HI', identity_line: true,
                facet: 'ARM', facet_row: 'SEX' };

test('grid shift plot, free: each panel keeps its own square x = y range', () => {
  const r = h.draw({ ...SHIFT, facet_scales: 'free' }, F.data, F.columns, { width: 900, keepOpen: true });
  try {
    assert.strictEqual(r.error, null);
    const slots = r.block._slots.filter((s) => s && s.chart);
    assert.ok(slots.length > 1);
    const doms = slots.map((s) => {
      const o = s.chart.getOption();
      assert.strictEqual(o.xAxis[0].min, o.yAxis[0].min);
      assert.strictEqual(o.xAxis[0].max, o.yAxis[0].max);
      return o.xAxis[0].min + ':' + o.xAxis[0].max;
    });
    assert.ok(new Set(doms).size > 1, doms.join(' '));
  } finally {
    r.env.close();
  }
});

// "free_grid": ggplot2's facet_grid() scales. x shared down a column, y along a row, and a
// category axis lists its column's categories.
const byLine = (slots, key, read) => {
  const out = new Map();
  for (const s of slots) {
    if (!out.has(s[key])) out.set(s[key], new Set());
    out.get(s[key]).add(read(s));
  }
  return [...out.values()];
};

test('grid box plot by visit, free_grid: a column lines up its visits, a row shares y', () => {
  const r = h.draw({ ...BASE, type: 'boxplot', category: 'AVISIT', value: 'AVAL', orientation: 'vertical',
                     facet: 'ARM', facet_row: 'SEX', facet_scales: 'free_grid' }, F.data, F.columns,
                   { width: 900, keepOpen: true });
  try {
    assert.strictEqual(r.error, null);
    const slots = r.block._slots.filter((s) => s && s.chart);
    const y = (s) => {
      const a = s.chart.getOption().yAxis[0];
      assert.ok(a.min != null);
      return a.min + ':' + a.max;
    };
    assert.ok(byLine(slots, 'gridRow', y).every((d) => d.size === 1));
    const x = (s) => JSON.stringify(s.chart.getOption().xAxis[0].data);
    assert.ok(byLine(slots, 'gridCol', x).every((d) => d.size === 1));
  } finally {
    r.env.close();
  }
});

test("grid waterfall, free_grid: each column lists its arm's subjects", () => {
  const r = h.draw({ ...WATERFALL, facet_row: 'SEX', facet_scales: 'free_grid' }, F.data, F.columns,
                   { width: 900, keepOpen: true });
  try {
    assert.strictEqual(r.error, null);
    const slots = r.block._slots.filter((s) => s && s.chart);
    const cats = byLine(slots, 'gridCol', (s) => JSON.stringify(s.chart.getOption().xAxis[0].data));
    assert.ok(cats.every((d) => d.size === 1));
    const perArm = [...own(false).values()].map((x) => x.size).sort();
    assert.deepStrictEqual(cats.map((d) => JSON.parse([...d][0]).length).sort(), perArm);
  } finally {
    r.env.close();
  }
});

test('grid scatter, free_grid: x shared down each column, y along each row', () => {
  const r = h.draw({ ...SHIFT, identity_line: false, facet_scales: 'free_grid' }, F.data, F.columns,
                   { width: 900, keepOpen: true });
  try {
    assert.strictEqual(r.error, null);
    const slots = r.block._slots.filter((s) => s && s.chart);
    const ax = (key) => (s) => {
      const a = s.chart.getOption()[key][0];
      assert.ok(a.min != null);
      return a.min + ':' + a.max;
    };
    assert.ok(byLine(slots, 'gridCol', ax('xAxis')).every((d) => d.size === 1));
    assert.ok(byLine(slots, 'gridRow', ax('yAxis')).every((d) => d.size === 1));
  } finally {
    r.env.close();
  }
});
