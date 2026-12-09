// @ts-check
/**
 * Chart block: the individual option (scatter, line, band), one ECharts
 * option per panel. The series come from option-points.js or option-band.js;
 * this file adds the helper lines, the identity line and the band's limits
 * on one markLine, the legend's empty series, the axes, the tooltip and the
 * brush toolbox. A panel result also carries the state its slot gets: the
 * hover tracker, the line picker's registry (`focus`), the band picker's
 * ribbons (`band`) and whether it is brushed. Beside it:
 * the legend chips and the highlight patch.
 */
(function () {
  'use strict';
  // Room over the plot for the label of a vertical reference line.
  const V_LINE_LABEL_H = 16;
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;
  const option = /** @type {any} */ (NS.option = NS.option || {});

  // The canvas height, before turned x labels add their gutter.
  const PANEL_H = 378;
  // The grid's left and right margins, which the x labels do not get.
  const X_INSET = 71;

  // ECharts builds the brush drag controller only for a rendered
  // toolbox, so one is rendered with no size, outside the canvas.
  /** @param {any} feature */
  const hiddenToolbox = (feature) =>
    ({ show: true, itemSize: 0, itemGap: 0, right: -40, top: -40, feature });
  const BRUSH_TOOLS = ['rect', 'lineX', 'clear'];

  const { identityDomain, pos, logDomains, clampBand } = option.domainParts;

  /** What every part of a panel's option reads: config, colours, the panel's
   * log domains (null on a linear axis) and the measured x labels.
   * @param {any} m @param {any} look @param {number} width */
  const panelContext = (m, look, width) => {
    const { cfg, ink, theme } = look;
    const lx = (look.logDom && look.logDom.x) || null;
    const ly = (look.logDom && look.logDom.y) || null;
    const title = (/** @type {any} */ col) => NS.axes.axisTitle(look.columns, col);
    const xCats = m.x.cats;
    // Measured before the height: turned labels grow the canvas.
    const xlab = xCats ? NS.axes.xAxisLabels(xCats, width - X_INSET, true, look.measure, ink) : null;
    return { m, look, width, cfg, ink, theme, lx, ly, title, lm: cfg.line_width, xCats, xlab,
             isLine: m.isLine, isBand: m.isBand, isTime: m.x.type === 'time' };
  };

  /** The panel's series from the band or the points part, with what the option
   * needs beside them. @param {any} k @param {any} panel */
  const panelSeries = (k, panel) => {
    const { m, look, lx, ly, width } = k;
    if (k.isBand) {
      // On a log axis the band's series are clamped above the axis's floor.
      const band = look.derived.band || {};
      const b = option.bandParts.band(m, panel, ly ? { ...look, derived: { ...look.derived,
        band: { ...band, series: clampBand(band.series, ly.min) } } } : look);
      return { series: b.series, mlTarget: Math.max(b.markLineIdx, 0), bandMany: b.many,
               band: b.band, pts: null, labelPad: b.labelPad };
    }
    const pts = option.pointParts.points(m, panel, (lx || ly)
      ? { ...look, logFloorX: lx ? lx.min : null, logFloorY: ly ? ly.min : null } : look,
      width > X_INSET ? width - X_INSET : 0);
    return { series: pts.series, mlTarget: 0, bandMany: false, band: null, pts,
             labelPad: pts.labelPad };
  };

  /** `ref_lines` in one panel as markLine data: a dashed line at each column's mean in the panel,
   * in its `ref_line_colors` colour (else the reference red), labelled with the column's label, else
   * its name. On a log axis a line at or below zero is left out. With their values, which the y
   * axis takes in. @param {any} k @param {any} panel */
  const panelRefColumns = (k, panel) => {
    const { cfg, ink, ly, lm, look } = k;
    const colours = cfg.ref_line_colors && typeof cfg.ref_line_colors === 'object' ? cfg.ref_line_colors : {};
    const refs = option.domainParts.panelRefLines(cfg, panel)
      .filter((/** @type {{ value: number }} */ r) => !ly || pos(r.value));
    const data = refs.map((/** @type {{ col: string, value: number }} */ r) => {
      const own = typeof colours[r.col] === 'string' && colours[r.col] ? colours[r.col] : null;
      const text = NS.axes.axisTitle(look.columns, r.col);
      return {
        yAxis: r.value,
        lineStyle: { color: own || ink.danger, type: 'dashed', width: 1.5 * lm, opacity: 0.8 },
        // A function: a name with braces is not an ECharts template.
        label: { show: true, position: 'insideEndTop', color: own || ink.muted,
                 fontSize: ink.fontSize, fontWeight: 400, formatter: () => text }
      };
    });
    return { data, values: refs.map((/** @type {{ value: number }} */ r) => r.value) };
  };

  /** The helper lines, the band's limits and the identity line for the shared
   * markLine, with the domain both axes then share (`idDom`, null without
   * the identity line) and the `ref_lines` values (`refYs`).
   * @param {any} k @param {any} ext @param {any[]} series @param {any} panel */
  const panelRefData = (k, ext, series, panel) => {
    const { m, look, cfg, ink, lx, ly, lm, isBand, isLine } = k;
    const refData = [];
    // An unnamed line at 0 needs no label: the axis prints its value.
    /** @param {any} v @param {any} nm */
    const refText = (v, nm) => nm || (Number(v) === 0 ? null : undefined);
    /** @type {{ value: any, label: string | null }[]} */ (NS.labelled(cfg.x_lines)).forEach(({ value: v, label: nm }) => {
      if (lx && !pos(v)) return;
      if (m.x.type === 'category') {
        const c = NS.axes.catOf(v, m.x.cats || []);
        if (c == null) return;
        const text = nm || (c === String(v) ? null : String(v));
        refData.push(NS.axes.guideLine(c, true, lm, text, false, ink));
        return;
      }
      const at = m.x.encode ? m.x.encode(v) : Number(v);
      if (!Number.isFinite(at)) return;
      const text = m.x.type === 'time'
        ? (nm || NS.axes.fmtXVal(at, 'time', null, m.x.period === 'time' ? 'time' : null))
        : refText(v, nm);
      refData.push(NS.axes.guideLine(at, true, lm, text, false, ink));
    });
    /** @type {{ value: any, label: string | null }[]} */ (NS.labelled(cfg.value_lines)).forEach(({ value: v, label: nm }) => {
      if (ly && !pos(v)) return;
      refData.push(NS.axes.guideLine(Number(v), false, lm, refText(v, nm), false, ink));
    });
    const cols = panelRefColumns(k, panel);
    for (const d of cols.data) refData.push(d);
    if (isBand) for (const r of option.bandParts.bandRefLines(cfg, look.derived, ext, ink, look.columns)) refData.push(r);
    // y = x is a diagonal only when both axes use the same scale.
    const identityOn = cfg.identity_line === true && !isLine &&
      m.x.type !== 'category' && m.y.type !== 'category' && !lx === !ly;
    /** @type {any} */
    let idDom = null;
    /** @type {any} */
    let idLog = null;
    if (identityOn && lx && ly) {
      idLog = NS.axes.logTicks(Math.min(lx.min, ly.min), Math.max(lx.max, ly.max));
      if (idLog) idDom = [idLog.min, idLog.max];
    } else if (identityOn) {
      idDom = identityDomain(series);
    }
    if (idDom) {
      refData.push([
        { coord: [idDom[0], idDom[0]],
          lineStyle: { color: ink.muted, type: 'dashed', width: 1.5 * lm } },
        { coord: [idDom[1], idDom[1]] }
      ]);
    }
    return { refData, idDom, idLog, refYs: cols.values };
  };

  /** The y axis takes in the panel's `ref_lines`: an end a line lies beyond moves a rounded step
   * past it (as `value_lines` on a bar); an area keeps 0. A shared scale reads the panels back.
   * @param {any} yAxis @param {number[]} refYs @param {boolean} area */
  const refLineEnds = (yAxis, refYs, area) => {
    if (!refYs.length) return;
    const e = NS.axes.lineEdges(refYs, area);
    const lo = NS.minOf(refYs), hi = NS.maxOf(refYs);
    yAxis.min = (/** @type {any} */ d) => (lo < d.min ? e.min(d) : (area ? Math.min(0, d.min) : undefined));
    yAxis.max = (/** @type {any} */ d) => (hi > d.max ? e.max(d) : undefined);
    if (area) yAxis.scale = false;
  };

  /** @param {any} k @param {any} ext @param {any} idDom @param {any} idLog @param {number[]} refYs */
  const panelAxes = (k, ext, idDom, idLog, refYs) => {
    const { m, cfg, ink, lx, ly, xCats, xlab, isLine, isTime } = k;
    // A line chart reads values off the y grid and dates off the crosshair,
    // so it has no x grid and no y axis line.
    const grid = { lineStyle: { color: ink.border, type: 'solid', width: 1 } };
    const xTitle = NS.axisName(k.title(m.x.col), m.x.col, cfg, k.look.derived, { unit: false });
    /** @type {any} */
    const xAxis = {
      ...NS.axes.valueAxis(ink, m.x.type, xTitle, xlab && xlab.bottom ? xlab.bottom + 16 : 28),
      axisLabel: xlab ? xlab.axisLabel : {
        color: ink.muted, fontSize: ink.fontSize, hideOverlap: true,
        // A date axis labels years, then months, then days as it zooms in.
        ...(isTime ? { formatter: { year: '{yyyy}', month: '{MMM}', day: '{d} {MMM}',
                                    hour: '{HH}:{mm}', minute: '{HH}:{mm}' } } : {})
      },
      axisTick: { show: false },
      splitLine: isLine ? { show: false } : grid,
      scale: true
    };
    if (xCats) xAxis.data = xCats;
    if (idDom && m.x.type === 'value') { xAxis.min = idDom[0]; xAxis.max = idDom[1]; }
    if (lx) NS.axes.logAxis(xAxis, idLog || lx);
    /** @type {any} */
    const yAxis = {
      ...NS.axes.valueAxis(ink, m.y.type, NS.axisName(k.title(m.y.col), m.y.col, cfg, k.look.derived), 46,
                           { format: m.y.type === 'value' && NS.valueFormat(cfg, { unit: false }) }),
      nameRotate: 90,
      axisTick: { show: false },
      ...(isLine ? { axisLine: { show: false } } : {}),
      splitLine: grid,
      scale: true
    };
    if (m.y.cats) yAxis.data = m.y.cats;
    if (idDom && m.y.type === 'value') { yAxis.min = idDom[0]; yAxis.max = idDom[1]; }
    if (ext) { yAxis.min = ext.lo; yAxis.max = ext.hi; }
    if (!ext && !idDom && !ly && m.y.type === 'value') refLineEnds(yAxis, refYs, cfg.type === 'area');
    if (cfg.type === 'area' && m.y.type === 'value' && yAxis.min == null) {
      yAxis.scale = false;
      yAxis.min = (/** @type {any} */ v) => Math.min(0, v.min);
    }
    if (ly) NS.axes.logAxis(yAxis, idLog || ly);
    const scrimAxis = { type: 'value', min: 0, max: 1, show: false, axisPointer: { show: false } };
    return { xAxis, yAxis, scrimAxis };
  };

  /** One panel's option and the state its slot gets. @param {any} m @param {any} panel
   * @param {any} look @param {number} width */
  const panelOption = (m, panel, look, width) => {
    const k = panelContext(m, look, width);
    const { cfg, ink, theme, ly, isLine, isBand, isTime, xlab, xCats } = k;
    const { series, mlTarget, bandMany, band, pts, labelPad } = panelSeries(k, panel);

    // On a log axis the band's frame is the log domain.
    const ext = (isBand && m.y.type === 'value' && series.length)
      ? (ly ? { lo: ly.min, hi: ly.max } : option.bandParts.bandExtent(cfg, look.derived, panel, bandMany)) : null;

    // One markLine per series is all ECharts allows, so they share one.
    const { refData, idDom, idLog, refYs } = panelRefData(k, ext, series, panel);
    if (series.length > 0 && refData.length) {
      series[series[mlTarget] ? mlTarget : 0].markLine = {
        silent: true, symbol: 'none',
        lineStyle: { color: ink.danger, type: 'dashed', width: 1.5 * k.lm },
        label: { show: false },
        data: refData
      };
    }
    // With a series column apart from the colour, the chips are colour values
    // no series is named after: an empty series per chip for the legend to bind.
    if (m.byColor && m.legend) {
      for (const it of m.legend.items) {
        series.push({
          type: isLine ? 'line' : 'scatter', name: it.name, data: [],
          itemStyle: { color: it.color }, lineStyle: { color: it.color },
          showSymbol: false, silent: true
        });
      }
    }

    const { xAxis, yAxis, scrimAxis } = panelAxes(k, ext, idDom, idLog, refYs);

    // A line, a band and a scatter with series are clicked, not brushed (a
    // brush would race the click on a point).
    const brushable = m.x.type !== 'category' && !isLine && !isBand && !m.seriesCol;
    const hover = { si: null };
    // A crowd of lines (one per series): the line nearest the cursor is what
    // the tooltip names and a click takes, and hover promotes it over a veil
    // (family-individual.js). A few lines are read off the tooltip at the
    // cursor's x, and hover draws nothing.
    const crowd = isLine && m.crowd && pts;
    /** @type {{ veil?: string }} */
    const scrimState = {};
    if (crowd) for (const s of option.pointParts.lineOverlay(scrimState)) series.push(s);
    const focus = crowd ? Object.assign(scrimState, {
      series, stepMode: pts.stepMode || null, smoothOn: pts.smoothOn,
      xAxisType: m.x.type, xOrder: m.x.order, markerPx: pts.markerPx, focusW: pts.focusW,
      yLog: !!ly
    }) : null;

    const opt = {
      ...(theme ? {} : { backgroundColor: 'transparent' }),
      // Dates are placed and labelled in UTC: R writes them without a zone.
      ...(isTime ? { useUTC: true } : {}),
      textStyle: { fontFamily: ink.face },
      // Only the first draw animates: a merge-patch morphs lines while the
      // dots jump to the new layout.
      animationDurationUpdate: 0,
      tooltip: isLine ? option.pointParts.lineTooltip(m, look, hover) : option.pointParts.pointTooltip(m, look),
      // Hidden: its selection model is what the chips toggle.
      legend: { show: false },
      // A vertical reference line's label sits above the plot, where a facet
      // strip would cover it: the plot moves down to make room.
      grid: { left: 66, right: 5 + labelPad, top: NS.PLOT_TOP + (NS.labelled(cfg.x_lines).length ? V_LINE_LABEL_H : 0),
              bottom: 52 + (xlab ? xlab.bottom : 0) },
      xAxis: crowd ? [xAxis, scrimAxis] : xAxis,
      yAxis: crowd ? [yAxis, scrimAxis] : yAxis,
      // The drag zoom is zoom.js's, on every continuous axis (zoom-option.js).
      toolbox: brushable ? hiddenToolbox({ brush: { type: BRUSH_TOOLS } }) : undefined,
      // With a drill target, ECharts dims the points outside the rectangle
      // while the reader drags, as a latched selection would, and reports
      // every move: the drill is sent once, at the end of the drag.
      brush: brushable ? {
        toolbox: BRUSH_TOOLS, xAxisIndex: 0, yAxisIndex: 0,
        brushStyle: { color: 'rgba(0, 114, 178, 0.1)', borderColor: 'rgba(0, 114, 178, 0.5)',
                      borderWidth: 1 },
        ...(NS.transientDrill(cfg)
          ? { outOfBrush: { opacity: NS.SEL_DIM * cfg.point_opacity }, throttleDelay: 0 }
          : { throttleDelay: 300 })
      } : undefined,
      series
    };
    const panelH = NS.panelH(cfg, PANEL_H) + (xlab ? xlab.bottom : 0);
    return {
      option: NS.cardTooltip(NS.quietHover(opt, cfg), ink),
      height: panelH + 'px',
      panelH,
      xFit: xlab ? { labels: xCats, inset: X_INSET, decimate: true, nameGap: true,
                     gutter: xlab.bottom, key: xlab.key } : null,
      hover, focus, band, brushable
    };
  };

  /**
   * @param {any} m the individual model
   * @param {ChartLook} look
   */
  const individual = (m, look) => {
    const logs = (m.logX || m.logY) ? logDomains(m, look.cfg, look.derived) : null;
    const dropped = (m.logDropped || 0) + (logs ? logs.dropped : 0);
    const logNote = dropped
      ? `Log scale: ${dropped} value${dropped === 1 ? '' : 's'} at or below zero not shown.` : null;
    return {
      panels: m.panels.map((/** @type {any} */ panel, /** @type {number} */ i) =>
        panelOption(m, panel, logs ? { ...look, logDom: { x: logs.x[i], y: logs.y[i] } } : look,
                    (look.widths || [])[i] || 0)),
      labelNote: [m.capMessage, logNote].filter(Boolean).join(' ') || null
    };
  };

  /** The legend band's chips: the colour's, and a `shape` column's markers as a group after them.
   * @param {any} m */
  const individualLegend = (m) => {
    const colour = m.legend && m.legend.items.length ? m.legend : null;
    if (!m.shape) return colour;
    const syms = NS.SHAPE_SYMBOLS;
    const shapes = { col: m.shape.col, items: m.shape.levels.map((/** @type {string} */ name, /** @type {number} */ i) =>
      ({ name, symbol: syms[i % syms.length] })) };
    return { ...(colour || { col: null, items: [] }), shapes };
  };

  /** Is a series one of the panel's marks, not an overlay? @param {any} s */
  const isMark = (s) => s && s.id == null && !s.silent &&
    (s.type === 'scatter' || s.type === 'line');

  /** A `shape` overlay's patch: each marker faded with its line.
   * @param {any} s @param {boolean} filtered @param {(name: any) => boolean} onLevel */
  const shapePatch = (s, filtered, onLevel) => ({
    data: (s.data || []).map((/** @type {any} */ d) => (filtered && !onLevel(d.lv)
      ? { ...d, itemStyle: { ...d.itemStyle, opacity: NS.SEL_DIM } } : d))
  });

  /**
   * The highlight patch for one panel, from the series the panel was drawn
   * with: a line, a band level or a scatter series is lit when its keys match
   * the filter; on a filter of a column a scatter series does not carry, each
   * point by its own row. A range filter lights the scatter points inside it,
   * and the lines and band levels with a point inside it; its facet key, in
   * `filters`, lights the panel. Overlays follow their series. A lit point
   * is outlined and a lit line drawn a pixel wider; the rest fade
   * (NS.selStyle()). Without a filter, and nothing dimmed from before, the
   * patch is empty.
   * @param {any} m @param {any} panel @param {any[]} drawn the panel option's series
   * @param {((keys: Record<string, any>, rows: any) => boolean) | null} lit
   * @param {boolean} wasDimmed
   * @param {Record<string, any[]> | null} filters
   * @param {{ x_range: any[], y_range: any[] | null } | null} [range]
   * @param {Ink} [ink]
   * @returns {{ series: any[], dimmed: boolean }}
   */
  const individualPatch = (m, panel, drawn, lit, wasDimmed, filters, range, ink = NS.INK_DEFAULT) => {
    if (!lit && !range && !wasDimmed) return { series: drawn.map(() => ({})), dimmed: false };
    const inRange = range ? (/** @type {any[]} */ p) => NS.keys.pointInRange(p, range) : null;
    const NONE = '\u0000';
    const keyOf = (/** @type {any} */ name) => (name == null ? NONE : String(name));
    // A highlight splits a scatter level into muted and highlighted parts
    // (model-individual.js): `byPart` finds the part a drawn series is,
    // `byLevel` the whole level.
    const MUTED = '\u0002';
    /** @type {Map<string, any>} */
    const byPart = new Map();
    /** @type {Map<string, { rows: any[], pts: any[] }>} */
    const byLevel = new Map();
    for (const s of panel.series) {
      byPart.set(keyOf(s.level) + (s.muted ? MUTED : ''), s);
      const k = keyOf(s.level);
      const all = byLevel.get(k) || { rows: [], pts: [] };
      byLevel.set(k, { rows: all.rows.concat(s.rows), pts: all.pts.concat(s.pts) });
    }
    const keyCols = new Set(m.splitCol ? [m.splitCol] : []);
    if (m.facet) keyCols.add(m.facet);
    const byRow = !!lit && !!filters && Object.keys(filters).some((c) => !keyCols.has(c));
    const perPoint = (byRow || !!inRange) && !m.isLine && !m.isBand;
    /** @type {Map<string, boolean>} */
    const levelLit = new Map();
    /** @param {any} name */
    const onLevel = (name) => {
      if (!lit && !inRange) return true;
      const k = keyOf(name);
      if (!levelLit.has(k)) {
        const ms = byLevel.get(k);
        const keys = NS.model.individualKeys(m, panel.facet, name);
        const rows = () => (ms ? ms.rows
          : (m.splitCol && name != null ? m.ix.get(panel.rows, m.splitCol, 'nz', String(name))
            : panel.rows));
        let on = lit ? lit(keys, rows) : true;
        // A line or a band level is lit when one of its points is in range.
        if (on && inRange && ms) on = ms.pts.some(inRange);
        levelLit.set(k, on);
      }
      return /** @type {boolean} */ (levelLit.get(k));
    };
    const filtered = !!lit || !!inRange;
    const DIM = NS.SEL_DIM;
    const series = drawn.map((/** @type {any} */ s) => {
      // The shape markers of a line follow their line.
      if (s && s.blockrShape) return shapePatch(s, filtered, onLevel);
      if (!s || s.id != null) return {};
      // A scatter's points fade from `point_opacity`, which they are drawn at.
      const full = isMark(s) && s.type === 'scatter' && !m.isBand
        ? (s.itemStyle.opacity ?? NS.POINT_OPACITY) : 1;
      /** @param {boolean} on */
      const look = (on) => NS.selStyle(on, filtered, ink, s.itemStyle, full);
      if (s.silent && s.type !== 'custom' && Array.isArray(s.data) && !s.data.length) return {};
      const ms = byPart.get(keyOf(s.name) + (s.blockrMuted ? MUTED : ''));
      if (isMark(s) && s.type === 'scatter' && ms) {
        if (perPoint) {
          let any = false;
          const keyOn = byRow || !lit || lit(NS.model.individualKeys(m, panel.facet, s.name), () => ms.rows);
          const data = ms.pts.map((/** @type {any} */ p, /** @type {number} */ j) => {
            const on = keyOn && (!byRow || NS.keys.rowMatches(ms.rows[j], filters)) &&
              (!inRange || inRange(p));
            if (on) any = true;
            return { value: p, itemStyle: look(on) };
          });
          // Both parts of a highlighted level answer for it.
          levelLit.set(keyOf(s.name), any || levelLit.get(keyOf(s.name)) === true);
          return { data, itemStyle: { opacity: full } };
        }
        return { data: ms.pts, itemStyle: look(onLevel(s.name)) };
      }
      const on = onLevel(s.name);
      if (s.type === 'line') {
        const mark = isMark(s);
        const base = m.isBand ? 1 : (mark ? m.lineOpacity : 0.9);
        const w = s.lineStyle && s.lineStyle.width;
        return { lineStyle: { opacity: on ? base : base * DIM,
                              ...(mark && w ? { width: filtered && on ? w + 1 : w } : {}) },
                 ...(mark ? { itemStyle: { opacity: on ? 1 : DIM } } : {}) };
      }
      return { itemStyle: look(on) };
    });
    return { series, dimmed: filtered };
  };

  Object.assign(option, { individual, individualLegend, individualPatch });
})();
