// @ts-check
/**
 * Chart block: the timeline (gantt) model.
 *
 * Rows and config in, what to draw out: the panels (one per facet level
 * holding rows), their lanes in sort order, the lane and facet counts, the
 * colour levels, and one mark per row with an x. A mark is a tuple, since a
 * swim-lane chart has a mark per event; ECharts hands it back as
 * `params.value` on a click:
 *
 *   [start, end, lane, term, colour, label, series, drill, tooltip, open]
 *
 * start and end are x coordinates (a category index on a category x, ms on
 * a time x; end is start for an event without one), lane is the lane's position in the
 * panel, term the lane value as a string, colour/label/series/drill the
 * columns' values or '', tooltip the tooltip fields' values or 0. With an
 * `open` column, open is 1 where it is TRUE (an ongoing event) and 0 elsewhere;
 * an open event without an end runs to the last x or end in the data.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;
  const model = /** @type {any} */ (NS.model);

  /**
   * @typedef {{ facet: string, label: string | null, lanes: string[],
   *             laneCounts: Map<string, any> | null, marks: any[][],
   *             rows: any[] }} TimelinePanel
   * @typedef {{ family: 'timeline', empty: VizEmpty | null,
   *             x: { col: string, type: string, cats: string[] | null,
   *                  period: string | null },
   *             y: { col: string }, xend: string | null, series: string | null,
   *             label: string | null, color: { col: string, levels: any[], scale: any } | null,
   *             facet: string | null, nFacets: number, single: boolean,
   *             ttFields: string[], panels: TimelinePanel[] }} TimelineModel
   */

  /** The x axis: its type (a Date or date-time is a time axis), its categories, and the period
   * a time axis is sampled at. @param {VizColumn[]} columns @param {any[]} rows @param {string} x */
  const xAxisOf = (columns, rows, x) => {
    const type = NS.axes.axisTypeFor(columns, rows, x, { temporal: true });
    return { col: x, type,
             cats: type === 'category' ? NS.axes.orderedCategories(columns, rows, x) : null,
             period: type === 'time' ? NS.axes.timePeriod(rows, x) : null };
  };

  /** An x value as a coordinate: a category's first position, a date in ms (it arrives as an ISO
   * string), or the number. @param {string} type @param {string[] | null} cats
   * @returns {(v: any) => number} */
  const xCoordOf = (type, cats) => {
    const xPos = cats ? NS.firstIndex(cats) : null;
    if (xPos) return (v) => xPos.get(String(v ?? '')) ?? 0;
    return type === 'time' ? NS.axes.timeValue : Number;
  };

  // Lanes in sort order: by name for 'alpha', else by the smallest value
  // per lane of x ('onset') or of a column; a lane without one is left out.
  /** @param {VizColumn[]} columns @param {ChartSettings} cfg @param {string} x
   * @param {string} y @param {(v: any) => number} xCoord
   * @returns {(rs: any[]) => string[]} */
  const termSorter = (columns, cfg, x, y, xCoord) => (rs) => {
    const sb = cfg.sort_by || 'onset';
    const sortDir = cfg.sort_dir === 'desc' ? -1 : 1;
    if (sb === 'alpha') {
      return [...new Set(rs.map((r) => String(r[y] ?? '')))]
        .sort((a, b) => a.localeCompare(b) * sortDir);
    }
    const sortCol = (sb === 'onset') ? x : sb;
    // Another column sorts on its number, a date or date-time in ms.
    const sv = sortCol === x ? xCoord
      : (V.util.isTemporal(NS.axes.colMeta(columns, sortCol)) ? NS.axes.timeValue : Number);
    // A plain object on purpose: its key order (integer-like keys first)
    // is the tie order.
    /** @type {Record<string, number>} */
    const mins = {};
    for (const r of rs) {
      const k = String(r[y] ?? '');
      const v = sv(r[sortCol]);
      if (!isNaN(v) && (mins[k] == null || v < mins[k])) mins[k] = v;
    }
    return Object.keys(mins).sort((a, b) => (mins[a] - mins[b]) * sortDir);
  };

  /** @param {{ rows: any[], ix: any, columns: VizColumn[], cfg: ChartSettings, derived: ChartDerived }} input
   * @returns {TimelineModel} */
  const timeline = ({ rows, ix, columns, cfg, derived }) => {
    const { xend, color, facet, series, label } = cfg;
    const open = cfg.open || null;
    // gate() let only a chart with x and y through.
    const x = /** @type {string} */ (cfg.x), y = /** @type {string} */ (cfg.y);
    const ttFields = model.tooltipFields(cfg);
    // The drill column's value rides on every mark.
    const drill = NS.drillColumn(cfg);
    /** @type {TimelineModel} */
    const out = {
      family: 'timeline', empty: null,
      x: { col: x, type: 'value', cats: null, period: null }, y: { col: y },
      xend: xend || null, series: series || null, label: label ?? null,
      color: null, facet: facet || null, nFacets: 1, single: true, ttFields, panels: []
    };
    if (!x || !y) {
      out.empty = NS.model.emptyState('Select X (start) and Y (term) columns');
      return out;
    }

    out.x = xAxisOf(columns, rows, x);
    const { type: xAxisType, cats: xCats } = out.x;

    const facets = model.facetLevels(rows, ix, cfg);
    out.nFacets = facets.length;
    out.single = facets.length === 1;

    const colorScale = NS.scaleFor(derived, color);
    if (color) {
      const levels = NS.axes.orderLevels(ix.levels(rows, color, 'nz'), colorScale, columns, color);
      if (levels.length) out.color = { col: color, levels, scale: colorScale };
    }

    const xCoord = xCoordOf(xAxisType, xCats);
    /** @param {any} v */
    const isOpen = (v) => v === true || v === 'TRUE' || v === 'true';
    /** @param {any} r @returns {number} */
    const endOf = (r) => (xend && r[xend] != null ? xCoord(r[xend]) : NaN);
    // Where an open event without an end stops: the last x or end in the data.
    let lastX = -Infinity;
    if (open) {
      for (const r of rows) {
        for (const v of [r[x] != null ? xCoord(r[x]) : NaN, endOf(r)]) {
          if (!Number.isNaN(v) && v > lastX) lastX = v;
        }
      }
    }

    const sortTerms = termSorter(columns, cfg, x, y, xCoord);

    const facetLabel = model.facetLabels(rows, cfg, out.nFacets);
    // A shared y gives every panel the same lanes; a free y keeps each its own.
    const sharedTerms = !NS.freeCategories(cfg) ? sortTerms(rows) : null;
    const lineTerms = model.lineCategories(cfg, rows, (/** @type {any} */ r) => r[facet], sortTerms);
    const countAxis = NS.countOn(cfg, 'axis');

    for (const fv of facets) {
      const prow = fv === '__all__' ? rows : ix.get(rows, facet, 'raw', fv);
      if (!prow.length) continue;
      const terms = sharedTerms || (lineTerms ? lineTerms(fv) : sortTerms(prow));
      /** @type {Map<string, number>} */
      const laneOf = new Map();
      terms.forEach((t, i) => laneOf.set(t, i));

      // One mark per row with an x and a known lane; `markRows` is the row
      // behind each mark, for a filter on a column the mark does not carry.
      const marks = [];
      const markRows = [];
      for (const r of prow) {
        if (r[x] == null) continue;
        const term = String(r[y] ?? '');
        const lane = laneOf.get(term);
        if (lane === undefined) continue;
        const s = xCoord(r[x]);
        // A date that does not parse has no place on a time axis.
        if (xAxisType === 'time' && Number.isNaN(s)) continue;
        const hasEnd = xend && r[xend] != null &&
          !Number.isNaN(xAxisType === 'time' ? xCoord(r[xend]) : Number(r[xend]));
        const op = open && isOpen(r[open]) ? 1 : 0;
        const e = hasEnd ? xCoord(r[xend]) : (op ? Math.max(lastX, s) : s);
        marks.push([s, e, lane, term, (color != null ? r[color] ?? '' : ''),
                    (label != null ? (r[label] ?? '') : ''),
                    (series != null ? r[series] ?? '' : ''),
                    (drill != null ? (r[drill] ?? '') : ''),
                    ttFields.length ? ttFields.map((/** @type {string} */ c) => r[c] ?? '') : 0,
                    ...(open ? [op] : [])]);
        markRows.push(r);
      }
      out.panels.push({
        facet: fv,
        label: facetLabel(fv),
        // Events per lane, or distinct ids; a lane has no "as is" value.
        lanes: terms, laneCounts: countAxis ? NS.labelCounts(prow, { id: cfg.id }, y) : null,
        marks, rows: markRows
      });
    }
    return out;
  };

  /** The keys of a timeline mark: its lane, and the facet in a facet panel. The colour is no key.
   * @param {Record<string, any>} cfg @param {any} facetVal @param {any[]} mark
   * @returns {Record<string, any>} */
  const timelineKeys = (cfg, facetVal, mark) => {
    /** @type {Record<string, any>} */
    const keys = { [cfg.y]: mark[3] };
    return model.facetKeys(keys, cfg.facet, cfg.facet_grid, facetVal);
  };

  /**
   * The filter a click on a timeline mark sends, or null. Auto: the mark's
   * keys. A drill column: the event's own value of it, none when it has none.
   * @param {Record<string, any>} cfg @param {any} facetVal @param {any[]} mark
   * @returns {Record<string, any[]> | null}
   */
  const timelineClick = (cfg, facetVal, mark) => {
    const drill = NS.drillColumn(cfg);
    if (!drill) return null;
    if (cfg.drill === 'auto') return NS.keys.fromKeys(timelineKeys(cfg, facetVal, mark));
    const dv = mark[7];
    if (dv == null || dv === '') return null;
    return { [drill]: [String(dv)] };
  };

  Object.assign(model, { timeline, timelineKeys, timelineClick });
})();
