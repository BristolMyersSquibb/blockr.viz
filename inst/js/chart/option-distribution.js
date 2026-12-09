// @ts-check
/**
 * Chart block: the boxplot and point range options. The model has already
 * summarised each slot (a group, or group and colour level); this draws a box
 * or a centre dot on an interval per slot (with `summary: 'none'` the dot
 * alone). A colour split gives each level its own series.
 *
 * The category axis holds one entry per group. The marks sit on a hidden value
 * axis that runs along it, group i at i: a split dodges its levels inside the
 * group's band, side by side, with the gap between groups wider than the gap
 * between levels.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;
  const option = /** @type {any} */ (NS.option = NS.option || {});

  /** The interval of a point range or an error bar as a custom series: a 1.5px line from lo to
   * hi without caps, as the box's whiskers. `encode` maps both ends to the value axis. @param {any} name @param {any[]} pts [slot, lo, hi]
   * each, or a datum `{ value: [slot, lo, hi], name }`
   * @param {string} clr @param {boolean} horizontal */
  const whiskerSeries = (name, pts, clr, horizontal) => ({
    type: 'custom',
    name,
    legendHoverLink: false,
    silent: true,
    z: 1,
    data: pts,
    encode: horizontal ? { y: 0, x: [1, 2] } : { x: 0, y: [1, 2] },
    renderItem: (/** @type {any} */ params, /** @type {any} */ api) => {
      const base = api.value(0), lo = api.value(1), hi = api.value(2);
      const pLo = horizontal ? api.coord([lo, base]) : api.coord([base, lo]);
      const pHi = horizontal ? api.coord([hi, base]) : api.coord([base, hi]);
      const st = api.style ? api.style() : null;
      const opacity = st && st.opacity != null ? st.opacity : 1;
      return {
        type: 'line',
        shape: { x1: pLo[0], y1: pLo[1], x2: pHi[0], y2: pHi[1] },
        style: { stroke: clr, lineWidth: 1.5, opacity }
      };
    }
  });

  // A split's levels fill this share of their group's band, and a box this
  // share of its level's place in it.
  const DODGE_SPAN = 0.75;
  const BOX_FILL = 0.8;
  // The bounds of ECharts' boxWidth default.
  const BOX_MIN = 7, BOX_MAX = 50;

  /** Where each slot sits on the position axis, and how wide a box is there, both in groups.
   * Group i is centred at i. A split puts a group's slots side by side around it, a step apart;
   * every group takes the step of the group with the most levels, so boxes are one width.
   * `bandPx`, the pixels a group gets, caps the step so a box at its widest keeps its gap.
   * @param {any[]} slots @param {boolean} split @param {number} bandPx
   * @returns {{ groups: string[], pos: number[], width: number }} */
  const slotLayout = (slots, split, bandPx) => {
    /** @type {Map<string, any[]>} */
    const byGroup = new Map();
    for (const s of slots) {
      if (!byGroup.has(s.group)) byGroup.set(s.group, []);
      /** @type {any[]} */ (byGroup.get(s.group)).push(s);
    }
    const groups = [...byGroup.keys()];
    if (!split) return { groups, pos: slots.map((s) => groups.indexOf(s.group)), width: 0.5 };
    const most = Math.max(1, ...[...byGroup.values()].map((l) => l.length));
    const cap = bandPx > 0 ? BOX_MAX / BOX_FILL / bandPx : Infinity;
    const step = Math.min(DODGE_SPAN / most, cap);
    const pos = slots.map((s) => {
      const peers = /** @type {any[]} */ (byGroup.get(s.group));
      return groups.indexOf(s.group) + (peers.indexOf(s) - (peers.length - 1) / 2) * step;
    });
    return { groups, pos, width: step * BOX_FILL };
  };

  /** What every part of a distribution's option reads.
   * @param {any} m @param {any} panel @param {any} look @param {number} plotW
   */
  const distributionContext = (m, panel, look, plotW) => {
    const { cfg } = look;
    const P = option.aggregatedCommon(look);
    const isBox = cfg.type === 'boxplot';
    const palette = NS.paletteOf(look.derived);
    const split = m.split;
    const scale = m.colorScale;
    const hexFor = (/** @type {string} */ lv, /** @type {number} */ i) =>
      (scale && scale.color && scale.color[lv]) || NS.paletteAt(palette, i);
    const slots = panel.slots;
    const vertical = cfg.orientation !== 'horizontal';
    // The plot's extent along the categories (the grid margins of distribution()).
    const alongPx = vertical ? (plotW ? plotW - 65 : 0)
      : Math.min(NS.PANEL_H_CAP, slots.length * 28);
    const groupCount = new Set(slots.map((/** @type {any} */ s) => s.group)).size;
    const layout = slotLayout(slots, split, alongPx / Math.max(1, groupCount));
    /** One entry per series level: its name (split only) and colour. */
    const levelInfo = (split ? m.levels : ['__all__']).map(
      (/** @type {string} */ lv, /** @type {number} */ li) =>
        ({ lv, li, name: split ? lv : undefined, hex: split ? hexFor(lv, li) : palette[0] }));
    return {
      m, panel, look, cfg, ink: look.ink, plotW, P, isBox, split, hexFor, slots, levelInfo,
      pos: layout.pos, boxWidth: layout.width, groups: layout.groups,
      SEP: NS.model.BOX_CAT_SEP,
      // A category's printed text (NS.displayOf()); the slots stay keyed by the value.
      shown: NS.displayOf(look.derived, cfg.category) || ((/** @type {any} */ v) => String(v)),
      vertical,
      bodyMeta: NS.agg.statMeta(cfg.summary || (isBox ? 'median_q1_q3' : 'mean_se')),
      whiskMeta: NS.agg.statMeta(cfg.whiskers || 'tukey'),
      // Whether a body has a range: not with summary "none", a point range's centres alone.
      ranged: cfg.summary !== 'none',
      levels: m.levels,
      // Each slot's key: its group, or group and level.
      cats: slots.map((/** @type {any} */ s) => s.cat),
      axisOn: NS.countOn(cfg, 'axis')
    };
  };

  /** The slots of a level that drew a body, with their slot index. @param {any} k
   * @param {string} lv @returns {Array<{ s: any, ci: number }>} */
  const drawnSlots = (k, lv) => k.slots
    .map((/** @type {any} */ s, /** @type {number} */ ci) => ({ s, ci }))
    .filter((/** @type {any} */ e) => e.s.level === lv && e.s.body);

  /** The box of one slot: a solid body in the level's colour, the median cut out of it in the
   * surface colour, whiskers without caps. ECharts' own boxplot draws body outline, whiskers and
   * median in one colour, so a solid body would hide the median; this draws the parts apart.
   * The datum is [position, whisker lo, body lo, centre, body hi, whisker hi]; the box is `width`
   * wide on the position axis, in pixels within [BOX_MIN, BOX_MAX] (a split's narrower boxes go
   * down to 2). @param {string} clr @param {string} cut @param {boolean} horizontal
   * @param {number} width @param {boolean} split */
  const boxRender = (clr, cut, horizontal, width, split) => (/** @type {any} */ params, /** @type {any} */ api) => {
    const ci = api.value(0);
    const v = [1, 2, 3, 4, 5].map((i) => api.value(i));
    if (v.some((x) => !Number.isFinite(x))) return null;
    const at = (/** @type {number} */ x) => horizontal ? api.coord([x, ci]) : api.coord([ci, x]);
    const px = horizontal ? api.size([0, width])[1] : api.size([width, 0])[0];
    const half = Math.max(split ? 2 : BOX_MIN, Math.min(BOX_MAX, px)) / 2;
    const st = api.style ? api.style() : null;
    const opacity = st && st.opacity != null ? st.opacity : 1;
    const [wLo, bLo, mid, bHi, wHi] = v.map(at);
    const a = horizontal ? 0 : 1; // the value axis coordinate
    const line = (/** @type {number[]} */ p, /** @type {number[]} */ q, /** @type {string} */ stroke,
                  /** @type {number} */ lineWidth) =>
      ({ type: 'line', shape: { x1: p[0], y1: p[1], x2: q[0], y2: q[1] }, style: { stroke, lineWidth, opacity },
         emphasisDisabled: true });
    const across = (/** @type {number[]} */ p) => horizontal
      ? [[p[0], p[1] - half], [p[0], p[1] + half]] : [[p[0] - half, p[1]], [p[0] + half, p[1]]];
    const lo = Math.min(bLo[a], bHi[a]), len = Math.abs(bHi[a] - bLo[a]);
    const body = horizontal
      ? { x: lo, y: mid[1] - half, width: len, height: 2 * half }
      : { x: mid[0] - half, y: lo, width: 2 * half, height: len };
    const [m0, m1] = across(mid);
    // emphasisDisabled: ECharts lightens a hovered custom shape otherwise.
    return {
      type: 'group',
      emphasisDisabled: true,
      children: [
        line(wLo, bLo, clr, 1.5),
        line(bHi, wHi, clr, 1.5),
        // A selected box is outlined (NS.selStyle(): its border, as stroke).
        { type: 'rect', shape: { ...body, r: 1.5 }, emphasisDisabled: true,
          style: { fill: clr, opacity,
                   ...(st && st.lineWidth > 0 ? { stroke: st.stroke, lineWidth: st.lineWidth } : {}) } },
        line(m0, m1, cut, 1.5)
      ]
    };
  };

  /** One box series per level, a custom series (see boxRender), a datum per drawn slot named by
   * the slot's key. @param {any} k */
  const distBoxSeries = (k) => k.levelInfo.flatMap((/** @type {any} */ { lv, li, name, hex }) => {
    const drawn = drawnSlots(k, lv);
    const box = {
      type: 'custom', name, id: '__box_' + li,
      data: drawn.map(({ s, ci }) => ({
        value: [k.pos[ci], s.whisker.lo, s.body.lo, s.body.center, s.body.hi, s.whisker.hi], n: s.n,
        name: s.cat })),
      encode: k.vertical ? { x: 0, y: [1, 2, 3, 4, 5] } : { y: 0, x: [1, 2, 3, 4, 5] },
      renderItem: boxRender(hex, k.ink.surface, !k.vertical, k.boxWidth, k.split),
      itemStyle: { color: hex }
    };
    if (!(k.cfg.connect_centers === true && drawn.length > 1)) return [box];
    // connect_centers: a line through the box centres (the median by default), in the
    // level's colour, under the boxes and silent so a box keeps the click and the tooltip.
    return [connectSeries(name, drawn.map(({ s, ci }) =>
      k.vertical ? [k.pos[ci], s.body.center] : [s.body.center, k.pos[ci]]), hex, 1), box];
  });

  /** A silent line through a level's centres, for connect_centers.
   * @param {string|undefined} name @param {number[][]} data @param {string} hex @param {number} z */
  const connectSeries = (name, data, hex, z) => ({
    type: 'line', name, legendHoverLink: false, silent: true,
    z, data, showSymbol: false,
    lineStyle: { color: hex, width: 1.4 }, itemStyle: { color: hex },
    emphasis: { disabled: true }, tooltip: { show: false }
  });

  /** Per level: a silent interval under a clickable centre dot (the dot alone with summary
   * "none"), and a line through the centres with connect_centers, all under the level's name.
   * @param {any} k */
  const distRangeSeries = (k) => {
    const { cfg, cats, vertical, pos, ranged } = k;
    /** @type {any[]} */
    const series = [];
    for (const { lv, name, hex } of k.levelInfo) {
      const drawn = drawnSlots(k, lv);
      const centers = drawn.map(({ s: { body: b, n }, ci }) => ({
        value: vertical ? [pos[ci], b.center] : [b.center, pos[ci]], name: cats[ci],
        center: b.center, n, ...(ranged ? { lo: b.lo, hi: b.hi } : {}) }));
      if (cfg.connect_centers === true && centers.length > 1) {
        series.push(connectSeries(name, centers.map((c) => c.value), hex, 2));
      }
      if (ranged && drawn.length) {
        series.push(whiskerSeries(name, drawn.map(({ s, ci }) =>
          ({ value: [pos[ci], s.body.lo, s.body.hi], name: cats[ci] })), hex, !vertical));
      }
      series.push({
        // The dot is ringed in the surface colour, as the box's median is cut out of it, and
        // opaque (ECharts draws a scatter at 0.8) so it is the box's full colour.
        type: 'scatter', name, data: centers, z: 4, symbolSize: 9,
        itemStyle: { color: hex, opacity: 1, borderColor: k.ink.surface, borderWidth: 1.5,
                     cursor: 'pointer' },
        emphasis: { disabled: true }
      });
    }
    return series;
  };

  /** `legend: "marks"` on a point range: each level's name at the centre of its centres.
   * @param {any} k */
  const distCentroidMarks = (k) => {
    const { ink, vertical } = k;
    /** @type {any[]} */
    const marks = [];
    for (const { lv, li } of k.levelInfo) {
      const at = drawnSlots(k, lv).map(({ s, ci }) =>
        vertical ? [k.pos[ci], s.body.center] : [s.body.center, k.pos[ci]]);
      const c = NS.cloudCentre(at);
      if (!c) continue;
      const mark = NS.nameMark('__legend_' + li, lv, c, vertical ? 'top' : 'right', ink,
                               { distance: 8 });
      mark.labelLayout = { moveOverlap: 'shiftY' };
      marks.push(mark);
    }
    return marks;
  };

  /** Outliers on their box's centre line, silent so the box keeps the click. @param {any} k */
  const distOutlierSeries = (k) => {
    const { cfg, isBox, slots, vertical, pos } = k;
    if (!(isBox && cfg.box_points === 'outliers')) return [];
    return k.levelInfo.map((/** @type {any} */ { lv, name, hex }) => {
      /** @type {Array<{ value: [number, number], name: string }>} */
      const pts = [];
      slots.forEach((/** @type {any} */ s, /** @type {number} */ ci) => {
        if (s.level !== lv) return;
        for (const v of s.outliers) {
          pts.push({ value: vertical ? [pos[ci], v] : [v, pos[ci]], name: s.cat });
        }
      });
      return {
        type: 'scatter', name, data: pts, silent: true,
        symbolSize: 5, z: 3, large: true, largeThreshold: 800,
        itemStyle: { color: hex, opacity: 0.85, borderColor: hex, borderWidth: 1 }
      };
    }).filter((/** @type {any} */ s) => s.data.length > 0);
  };

  /** The groups' category labels, gutter, x-label fit and formatter. With show_n on the axis a
   * group's label carries its count: the slot's, or on a split the panel's count over the group's
   * levels (`axisCounts`, distinct ids with an `id`), else the sum of its slots'.
   * @param {any} k
   */
  const distCategories = (k) => {
    const { look, plotW, split, slots, groups, axisOn, vertical, shown, panel } = k;
    /** @type {Map<string, string> | null} */
    const catLabelMap = axisOn ? new Map() : null;
    if (catLabelMap) {
      /** @type {Map<string, number>} */
      const sums = new Map();
      for (const s of slots) sums.set(s.group, (sums.get(s.group) || 0) + s.count);
      const counts = split && panel.axisCounts && k.cfg.id ? panel.axisCounts : sums;
      for (const g of groups) catLabelMap.set(g, NS.withCount(g, new Map([[g, counts.get(g) ?? 0]]), shown));
    }
    const catLabels = groups.map((/** @type {string} */ g) => catLabelMap
      ? /** @type {string} */ (catLabelMap.get(g)) : shown(g));
    const plain = groups.every((/** @type {string} */ g, /** @type {number} */ i) => catLabels[i] === g);
    const catFmt = catLabelMap
      ? (/** @type {string} */ v) => catLabelMap.get(v) || shown(v)
      : (plain ? null : shown);
    const fit = vertical ? option.barMarkParts.fitXLabels(catLabels, plotW, look, catFmt) : null;
    return { catLabels, gut: NS.axes.yGutter(catLabels, look.measure), catFmt,
             xlab: fit && fit.xlab, xFit: fit ? fit.xFit : undefined };
  };

  /** The tooltip formatter; the statistics it names are configurable.
   * @param {any} k
   */
  const distTooltip = (k) => {
    const { cfg, P, SEP, isBox, split, hexFor, slots, levels, bodyMeta, whiskMeta, shown,
            ranged } = k;
    const esc = V.util.esc;
    const ttHead = (/** @type {any} */ p) => {
      if (!split) return p.name == null || p.name === '' ? p.name : shown(p.name);
      const [g, ...rest] = String(p.name).split(SEP);
      return [shown(g), ...rest].join(' · ');
    };
    // A split lists every level of the group, the hovered one marked.
    const colorName = split ? esc(P.title(cfg.color) || cfg.color) + ' ' : '';
    const span = (/** @type {any} */ lo, /** @type {any} */ hi) =>
      V.util.num(lo) + ' – ' + V.util.num(hi);
    const splitTooltipFmt = (/** @type {any} */ p) => {
      const at = slots.find((/** @type {any} */ s) => s.cat === p.name);
      if (!at || !at.body) return '';
      const rows = slots
        .filter((/** @type {any} */ s) => s.group === at.group && s.body)
        .map((/** @type {any} */ s) => V.tooltip.row(colorName + esc(s.level),
          V.util.num(s.body.center) + (ranged ? ' (' + span(s.body.lo, s.body.hi) + ')' : ''),
          hexFor(s.level, levels.indexOf(s.level)), s === at));
      const foot = colorName + esc(at.level) + ' · n ' + at.n +
        (isBox && at.whisker ? ' · Whiskers (' + esc(whiskMeta.range) + ') ' +
          span(at.whisker.lo, at.whisker.hi) : '');
      return V.tooltip.head(esc(shown(at.group))) +
        V.tooltip.note(esc(bodyMeta.center) + (ranged ? ' (' + esc(bodyMeta.range) + ')' : '')) +
        rows.join('') + V.tooltip.SEP + V.tooltip.note(foot);
    };
    const pointTooltipFmt = (/** @type {any} */ p) => {
      const d = p.data;
      // n = 0 is an empty slot.
      if (!d || !d.n || (isBox && !Array.isArray(d.value))) return '';
      const h = ttHead(p);
      const lead = (h ? V.tooltip.head(esc(h), split ? p.color : null) : '') + V.tooltip.row('n', d.n);
      if (!isBox) {
        return lead + V.tooltip.row(esc(bodyMeta.center), V.util.num(d.center)) +
          (ranged ? V.tooltip.row(esc(bodyMeta.range), span(d.lo, d.hi)) : '');
      }
      // A box datum is [index, wLo, bLo, center, bHi, wHi].
      const five = d.value.slice(-5);
      return lead + V.tooltip.row(esc(bodyMeta.center), V.util.num(five[2])) +
        V.tooltip.row('Box (' + esc(bodyMeta.range) + ')', V.util.num(five[1]) + ', ' + V.util.num(five[3])) +
        V.tooltip.row('Whiskers (' + esc(whiskMeta.range) + ')', span(five[0], five[4]));
    };
    return split ? splitTooltipFmt : pointTooltipFmt;
  };

  /** The value axis, and along the categories the visible category axis (one entry per group)
   * with the hidden position axis the marks sit on, group i at i (slotLayout()).
   * @param {any} k @param {any} cat the result of `distCategories` */
  const distAxes = (k, cat) => {
    const { cfg, ink, P, groups, vertical } = k;
    // The value axis fits the data rather than holding zero.
    const valAxis = {
      ...NS.axes.valueAxis(ink, 'value', NS.unitTitle(P.title(cfg.measure), cfg),
                           vertical ? 45 : 30, { format: NS.valueFormat(cfg, { unit: false }),
                                                 grid: vertical ? 'dashed' : undefined }),
      scale: true
    };
    // Off the position axis's zero, which is the first group's centre.
    valAxis.axisLine = { ...valAxis.axisLine, onZero: false };
    const catAxis = NS.axes.categoryAxis(groups, ink,
      { xlab: cat.xlab, display: cat.catFmt, gut: cat.gut, ticks: true });
    const posAxis = { type: 'value', show: false, min: -0.5, max: groups.length - 0.5,
                      ...(catAxis.inverse ? { inverse: true } : {}) };
    return { valAxis, catAxes: [catAxis, posAxis] };
  };

  /** `ref_lines` on the value axis: a dashed line at each column's mean in the panel
   * (model-aggregated.js), in its `ref_line_colors` colour (else the reference red), labelled with
   * the column's label, else its name, as on a scatter (option-individual.js). They join the
   * `value_lines` on the first series' markLine. The axis ends then take in both, unless a limit
   * was set (`preset`). Mutates `series[0]` and `valAxis`.
   * @param {any[]} series @param {any} valAxis @param {boolean} onX @param {any} k
   * @param {{ min: any, max: any }} preset */
  const addRefLines = (series, valAxis, onX, k, preset) => {
    const { cfg, ink, look, panel } = k;
    const refs = /** @type {{ col: string, value: number }[]} */ (panel.refLines || []);
    if (!refs.length || !series.length) return;
    const colours = cfg.ref_line_colors && typeof cfg.ref_line_colors === 'object' ? cfg.ref_line_colors : {};
    const data = refs.map((r) => {
      const own = typeof colours[r.col] === 'string' && colours[r.col] ? colours[r.col] : null;
      const text = NS.axes.axisTitle(look.columns, r.col);
      return {
        [onX ? 'xAxis' : 'yAxis']: r.value,
        lineStyle: { color: own || ink.danger, type: 'dashed', width: 1.5, opacity: 0.8 },
        // A function: a name with braces is not an ECharts template.
        label: { show: true, position: onX ? 'start' : 'insideEndTop', color: own || ink.muted,
                 fontSize: ink.fontSize, fontWeight: 400, formatter: () => text }
      };
    });
    const ml = series[0].markLine;
    series[0].markLine = ml ? { ...ml, data: [...ml.data, ...data] }
      : { silent: true, symbol: 'none', data };
    const typed = /** @type {{ value: any }[]} */ (NS.labelled(cfg.value_lines))
      .map((x) => Number(x.value)).filter(Number.isFinite);
    const edges = NS.axes.lineEdges([...typed, ...refs.map((r) => r.value)], !valAxis.scale);
    if (preset.min == null) valAxis.min = edges.min;
    if (preset.max == null) valAxis.max = edges.max;
  };

  /**
   * @param {any} m @param {any} panel @param {any} look @param {number} plotW
   */
  const distribution = (m, panel, look, plotW) => {
    if (m.noValue) return null;
    const k = distributionContext(m, panel, look, plotW);
    const { cfg, ink, P, isBox, split, levels, cats, groups, vertical } = k;
    const series = isBox ? distBoxSeries(k) : distRangeSeries(k);
    if (!isBox && split && NS.legendPlan(m, cfg).marks === 'centroid') {
      series.push(...distCentroidMarks(k));
    }
    const pointSeries = distOutlierSeries(k);
    const cat = distCategories(k);
    const { xlab, gut } = cat;
    const bottomBase = 46 + (xlab ? xlab.bottom : 0);
    const { valAxis, catAxes } = distAxes(k, cat);
    const preset = { min: valAxis.min, max: valAxis.max };
    NS.axes.addValueLines(series, valAxis, !vertical, false, cfg.value_lines, ink);
    addRefLines(series, valAxis, !vertical, k, preset);
    const onPos = vertical ? { xAxisIndex: 1 } : { yAxisIndex: 1 };
    const allSeries = [...series, ...pointSeries].map((s) => ({ ...s, ...onPos }));
    return {
      xFit: cat.xFit,
      // Horizontal: one 28 px row per drawn slot, capped.
      panelH: vertical ? NS.panelH(cfg, 328) + (xlab ? xlab.bottom : 0)
        : NS.PLOT_TOP + Math.min(NS.PANEL_H_CAP, cats.length * 28) + bottomBase,
      labelNote: (!vertical && groups.length * 28 > NS.PANEL_H_CAP)
        ? NS.axes.thinnedLabelNote(NS.PANEL_H_CAP, groups.length, P.title(cfg.category)) : null,
      option: {
        ...P.base,
        tooltip: { trigger: 'item', confine: true, formatter: distTooltip(k) },
        legend: split ? { show: false, data: levels } : undefined,
        grid: vertical
          ? { left: 55, right: 10, top: NS.PLOT_TOP, bottom: bottomBase }
          : { left: gut.gridLeft, right: 5, top: NS.PLOT_TOP, bottom: bottomBase },
        xAxis: vertical ? catAxes : valAxis,
        yAxis: vertical ? valAxis : catAxes,
        series: allSeries
      }
    };
  };

  option.distributionParts = { distribution, whiskerSeries };
})();
