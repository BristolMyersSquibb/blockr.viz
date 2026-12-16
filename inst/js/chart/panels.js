// @ts-check
/**
 * Chart block: the facet panels' layout. A panel grid (facet_row) puts each
 * panel at its row and column, column strips on top and a header above each
 * row of panels; the
 * panels' numeric axes are shared across a wrap or along a grid's rows and
 * columns. Every grid panel labels its axes; each axis title shows once
 * per row or column.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;
  const mk = NS.mk;
  // What an x axis title takes below the labels, and the least bottom margin
  // that keeps the labels when the title is dropped.
  const X_NAME_ROOM = 16;
  const X_LABELS_BOTTOM = 30;

  /** In a grid, every row gets its grid key (NS.model.gridKey()). New keys
   * are new rows to the model and the index.
   * @param {ChartView} view @param {boolean} rowsChanged */
  const gridRows = (view, rowsChanged) => {
    const g = view.settings.facet_grid;
    const keep = NS.model.gridKeepsMissing(view.settings);
    const key = g ? g.row + '\u0000' + (g.col || '') + '\u0000' + keep : '';
    if (!rowsChanged && key === view._gridKeyOf) return;
    view._gridKeyOf = key;
    if (!g) return;
    const col = NS.model.GRID_COL;
    for (const r of view.data) r[col] = NS.model.gridKey(r, g, keep);
    if (!rowsChanged) {
      view._ix = new NS.RowIndex();
      view._rowsGen++;
    }
  };

  /** The grid's rows and columns, in level order, and the grid row the
   * first row header goes on (2 below a strip of column labels), or null
   * without a grid. A combination without rows has no panel and leaves its cell empty.
   * @param {ChartView} view @param {any} m @returns {ChartGridLayout | null} */
  const gridLayout = (view, m) => {
    const g = view.settings.facet_grid;
    if (!g || !m.panels.length) return null;
    const rows = new Set(), cols = new Set();
    for (const p of m.panels) {
      if (p.facet == null || p.facet === '__all__') return null;
      const lv = NS.model.gridLevels(p.facet);
      rows.add(lv.row);
      cols.add(lv.col);
    }
    const order = (/** @type {Set<string>} */ s) => [...s].sort();
    // A strip reads "(missing)" for a missing level and, when show_n covers
    // facets, counts the rows (or ids) its panels draw.
    const drawn = view.data.filter((r) => r[NS.model.GRID_COL] != null);
    /** @param {string | null} col */
    const labeller = (col) => {
      const counts = col && NS.countOn(view.settings, 'facet') ? NS.labelCounts(drawn, view.settings, col) : null;
      return (/** @type {string} */ lv) => {
        const n = counts ? NS.withCount(lv, counts).slice(lv.length) : '';
        return (lv === '' ? '(missing)' : lv) + n;
      };
    };
    const rowLab = labeller(g.row), colLab = labeller(g.col);
    const r = order(rows), c = order(cols);
    return { rows: r, cols: c, top: g.col ? 2 : 1, rowTitle: NS.axes.axisTitle(view.columns, g.row),
             rowLabels: r.map(rowLab), colLabels: c.map(colLab) };
  };

  /** A panel's cell: its grid row and column, after the strip of column
   * labels when there is one. Each row of panels sits below its header. @param {ChartSlot} slot
   * @param {ChartGridLayout | null} layout @param {any} facet */
  const place = (slot, layout, facet) => {
    const st = slot.container.style;
    if (!layout) {
      st.gridRow = st.gridColumn = '';
      slot.gridRow = slot.gridCol = null;
      return;
    }
    const lv = NS.model.gridLevels(facet);
    slot.gridRow = layout.rows.indexOf(lv.row);
    slot.gridCol = layout.cols.indexOf(lv.col);
    st.gridRow = String(layout.top + 2 * slot.gridRow + 1);
    st.gridColumn = String(slot.gridCol + 1);
  };

  /** The grid's strips: column levels on top, and above each row of panels a
   * header across the grid, "Sex: F", in the subtitle's font. Rebuilt on
   * every draw.
   * @param {ChartView} view @param {ChartGridLayout | null} layout */
  const strips = (view, layout) => {
    for (const el of view._stripEls) el.remove();
    view._stripEls = [];
    if (!layout) return;
    const top = layout.top;
    const add = (/** @type {string} */ cls, /** @type {string} */ text,
                 /** @type {number} */ row, /** @type {string} */ col) => {
      const el = mk('div', 'vz-chart-strip ' + cls, view.chartGrid);
      el.textContent = text;
      el.title = text;
      el.style.gridRow = String(row);
      el.style.gridColumn = col;
      view._stripEls.push(el);
      return el;
    };
    if (top === 2) {
      layout.colLabels.forEach((c, j) => {
        add('vz-chart-strip--col', c, 1, String(j + 1)).dataset.col = String(j);
      });
    }
    layout.rowLabels.forEach((r, i) => {
      const el = add('vz-chart-strip--row' + (i ? '' : ' vz-chart-strip--first'), r, top + 2 * i, '1 / -1');
      if (!layout.rowTitle) return;
      el.title = layout.rowTitle + ': ' + r;
      const name = mk('span', 'vz-chart-strip__name');
      name.textContent = layout.rowTitle + ': ';
      el.insertBefore(name, el.firstChild);
    });
  };

  /** In a grid, how each axis is shared: with "free" each panel keeps its own axes, so a shift
   * plot stays square around its identity line. "free_x" shares x down a column, "free_y" y
   * along a row, "free_grid" both, as ggplot2's facet_grid() does, else an axis is shared
   * across all panels. A free category axis lists each panel's own categories (model), so its
   * title shows on every panel. Null outside a grid.
   * @param {ChartSettings} cfg
   * @returns {{ xBy: 'col' | 'panel' | 'all', yBy: 'row' | 'panel' | 'all', xOwn: boolean, yOwn: boolean } | null} */
  const share = (cfg) => {
    if (!cfg.facet_grid) return null;
    const free = NS.facetFree(cfg);
    const cat = NS.freeCategories(cfg) ? NS.categoryAxis(cfg) : null;
    const both = free.x && free.y && cfg.facet_scales !== 'free_grid';
    return { xBy: both ? 'panel' : (free.x ? 'col' : 'all'),
             yBy: both ? 'panel' : (free.y ? 'row' : 'all'),
             xOwn: cat === 'x', yOwn: cat === 'y' };
  };

  // One numeric domain across the panels ("fixed"), read back off what each drew.
  // In a grid see share(). A shared value axis lands on a nice step.
  /** @param {ChartView} view */
  const harmonise = (view) => {
    const free = NS.facetFree(view.settings);
    const gs = share(view.settings);
    if (free.x && free.y && !gs) return;
    const slots = view._slots.filter((s) => s && s.chart);
    if (slots.length < 2) return;
    /** @param {string} key @param {ChartSlot[]} group */
    const shareAxis = (key, group) => {
      if (group.length < 2) return;
      let type = null;
      const extents = group.map((s) => {
        const comp = s.chart.getModel().getComponent(key, 0);
        if (!comp || comp.get('type') === 'category') return null;
        type = comp.get('type');
        return comp.axis.scale.getExtent();
      });
      const d = NS.axes.sharedDomain(extents);
      if (!d) return;
      /** @type {Record<string, number>} */ let patch = { min: d[0], max: d[1] };
      const roles = group[0].chart.__vzRoles;
      // A tick step sets the shared ends on its multiples (ticks.js).
      const tickStep = type === 'value' && roles
        ? V.ticks.roundOut(NS.ticks.settingOf(view.settings, roles[key]), d[0], d[1]) : null;
      if (tickStep) {
        patch = { min: tickStep[0], max: tickStep[1] };
      } else if (type === 'value') {
        const [min, max, interval] = NS.axes.niceShared(d[0], d[1]);
        patch = { min, max, interval };
      }
      // A set limit wins over the shared domain; the axis then picks its own steps.
      const [lo, hi] = NS.zoomOption.ends(view.settings, roles ? roles[key] : null, String(type));
      if (lo != null || hi != null) patch = { min: lo ?? patch.min, max: hi ?? patch.max };
      for (const s of group) s.chart.setOption({ [key]: [patch] }, { lazyUpdate: true });
    };
    if (!gs) {
      if (!free.x) shareAxis('xAxis', slots);
      if (!free.y) shareAxis('yAxis', slots);
      return;
    }
    for (const g of groups(slots, gs.xBy)) shareAxis('xAxis', g);
    for (const g of groups(slots, gs.yBy)) shareAxis('yAxis', g);
  };

  /** The slots by grid row, by grid column, one per group, or all in one group.
   * @param {ChartSlot[]} slots @param {'row' | 'col' | 'panel' | 'all'} by @returns {ChartSlot[][]} */
  const groups = (slots, by) => {
    if (by === 'all') return [slots];
    if (by === 'panel') return slots.map((s) => [s]);
    /** @type {Map<any, ChartSlot[]>} */ const out = new Map();
    for (const s of slots) {
      const k = by === 'row' ? s.gridRow : s.gridCol;
      if (!out.has(k)) out.set(k, []);
      /** @type {ChartSlot[]} */ (out.get(k)).push(s);
    }
    return [...out.values()];
  };

  /** In a grid each axis title appears once: y on the first panel of a
   * row, x on the lowest panel of a column, when that axis is shared along
   * the row or column. Every panel keeps its tick labels. A panel without
   * its x title gives that room back: the grid's bottom margin and the panel
   * shrink alike, so the plot keeps its height and the rows line up.
   * @param {ChartView} view */
  const axisTitles = (view) => {
    const gs = share(view.settings);
    const slots = view._slots.filter((s) => s && s.chart);
    for (const s of slots) s.innerTitles = null;
    if (!gs) return;
    const yAlongRow = !gs.yOwn;
    const xAlongCol = !gs.xOwn;
    /** @type {Map<any, number>} */ const firstCol = new Map();
    /** @type {Map<any, number>} */ const lastRow = new Map();
    for (const s of slots) {
      const c = /** @type {number} */ (s.gridCol), r = /** @type {number} */ (s.gridRow);
      if (!firstCol.has(s.gridRow) || c < /** @type {number} */ (firstCol.get(s.gridRow))) firstCol.set(s.gridRow, c);
      if (!lastRow.has(s.gridCol) || r > /** @type {number} */ (lastRow.get(s.gridCol))) lastRow.set(s.gridCol, r);
    }
    const off = { name: '' };
    for (const s of slots) {
      const inner = {
        x: xAlongCol && s.gridRow !== lastRow.get(s.gridCol),
        y: yAlongRow && s.gridCol !== firstCol.get(s.gridRow)
      };
      /** @type {Record<string, any>} */ const patch = {};
      const axis = (/** @type {string} */ key) => s.chart.getModel().getComponent(key, 0);
      if (inner.x && axis('xAxis')) patch.xAxis = [off];
      if (inner.y && axis('yAxis')) patch.yAxis = [off];
      if (!patch.xAxis && !patch.yAxis) continue;
      s.innerTitles = inner;
      const px = parseFloat(s.chartDiv.style.height);
      const grid = (s.chart.getOption().grid || [])[0] || {};
      const bottom = Number(grid.bottom);
      const cut = patch.xAxis && axis('xAxis').get('name')
        ? Math.min(X_NAME_ROOM, bottom - X_LABELS_BOTTOM) : 0;
      const shrink = cut > 0 && Number.isFinite(px);
      if (shrink) patch.grid = { bottom: bottom - cut };
      s.chart.setOption(patch, { lazyUpdate: true });
      if (!shrink) continue;
      // A later re-fit of the labels sizes the panel from this base.
      const fit = s.chart.__xFit;
      if (fit && fit.baseH != null) fit.baseH -= cut;
      if (view._setSlotHeight(s, Math.round(px - cut) + 'px')) s.chart.resize();
    }
  };

  /** The grid's left and right margins of a panel's plot, or null when the
   * option does not give them in px. @param {ChartSlot} s
   * @returns {[number, number] | null} */
  const plotMargins = (s) => {
    const g = (s.chart.getOption().grid || [])[0] || {};
    const l = Number(g.left), r = Number(g.right);
    return Number.isFinite(l) && Number.isFinite(r) ? [l, r] : null;
  };

  /** Facet titles and column labels centre on the plot, not on the panel,
   * whose left margin holds the y axis: their padding repeats the plot's
   * margins. A column label takes those of its column's top panel.
   * @param {ChartView} view */
  const centreLabels = (view) => {
    const slots = view._slots.filter((s) => s && s.chart);
    /** @param {HTMLElement} el @param {[number, number] | null} m */
    const pad = (el, m) => {
      el.style.paddingLeft = m ? m[0] + 'px' : '';
      el.style.paddingRight = m ? m[1] + 'px' : '';
    };
    for (const s of slots) if (s.labelEl) pad(s.labelEl, plotMargins(s));
    for (const el of view._stripEls) {
      if (el.dataset.col == null) continue;
      const col = slots.filter((s) => String(s.gridCol) === el.dataset.col)
        .sort((a, b) => /** @type {number} */ (a.gridRow) - /** @type {number} */ (b.gridRow));
      pad(el, col.length ? plotMargins(col[0]) : null);
    }
  };

  NS.panels = { gridRows, layout: gridLayout, place, strips, share, harmonise, groups, axisTitles,
                centreLabels };
})();
