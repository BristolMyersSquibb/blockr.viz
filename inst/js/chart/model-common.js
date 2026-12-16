// @ts-check
/**
 * Chart block: the model rules every family shares.
 *
 * The settings the builders read, from the payload's config, and the gate
 * in front of every draw: the empty states for no rows, an unset required
 * role, too many colour levels and a mapped column the rows do not carry.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;
  const model = /** @type {any} */ (NS.model = {});

  const FIXED = ['waterfall', 'pie', 'treemap'];

  // The grid key column and the separator between its row and column level,
  // as R joins them (chart_grid_data() in R/chart-derived.R).
  const GRID_COL = '.facet_grid';
  const GRID_SEP = '\u001f';

  /** A row's grid key: its row level, then its column level. A missing level
   * is '' when `keepMissing`, as a bar keeps a missing facet as its own panel;
   * else the row has no key and no panel, as a line drops it.
   * @param {Record<string, any>} row @param {{ row: string, col: string | null }} g
   * @param {boolean} [keepMissing] @returns {string | null} */
  const gridKey = (row, g, keepMissing = true) => {
    const miss = (/** @type {string | null} */ c) => c != null && (row[c] == null || row[c] === '');
    if (!keepMissing && (miss(g.row) || miss(g.col))) return null;
    const lv = (/** @type {string | null} */ c) => (c == null || row[c] == null ? '' : String(row[c]));
    return lv(g.row) + GRID_SEP + lv(g.col);
  };

  /** Does the grid keep a row with a missing level? A bar, unless `missing`
   * drops it; a line, scatter or timeline never draws such a row in a wrap
   * either. @param {Record<string, any>} cfg */
  const gridKeepsMissing = (cfg) => NS.familyOf(cfg.type) === 'aggregated' && cfg.missing !== 'drop';

  /** The facet levels of an individual or timeline chart, sorted. In a grid a
   * row without a key ('') has no panel.
   * @param {any[]} rows @param {any} ix @param {Record<string, any>} cfg @returns {string[]} */
  const facetLevels = (rows, ix, cfg) => {
    if (!cfg.facet) return ['__all__'];
    const lv = ix.levels(rows, cfg.facet, 'nz').slice().sort();
    return cfg.facet_grid ? lv.filter((/** @type {string} */ f) => f !== '') : lv;
  };

  /** A grid key split into its row and column level. @param {string} key */
  const gridLevels = (key) => {
    const i = String(key).indexOf(GRID_SEP);
    return i < 0 ? { row: String(key), col: '' } : { row: key.slice(0, i), col: key.slice(i + 1) };
  };

  /** With "free_grid" a grid's category axis lists the categories of its whole column (x) or
   * row (y), as ggplot2's facet_grid() does, so the panels of a column line up visit by visit.
   * Null otherwise, else a panel key's categories: `order` applied to the `items` whose key
   * (`keyOf`) falls on the same column or row.
   * @param {Record<string, any>} cfg @param {any[]} items @param {(it: any) => any} keyOf
   * @param {(items: any[]) => string[]} order @returns {((key: any) => string[]) | null} */
  const lineCategories = (cfg, items, keyOf, order) => {
    if (!cfg.facet_grid || cfg.facet_scales !== 'free_grid' || !NS.freeCategories(cfg)) return null;
    const byRow = NS.categoryAxis(cfg) === 'y';
    const lineOf = (/** @type {any} */ key) => (byRow ? gridLevels(key).row : gridLevels(key).col);
    /** @type {Map<string, string[]>} */ const memo = new Map();
    return (key) => {
      const line = lineOf(key);
      if (!memo.has(line)) {
        memo.set(line, order(items.filter((it) => {
          const k = keyOf(it);
          return k != null && k !== '' && lineOf(k) === line;
        })));
      }
      return /** @type {string[]} */ (memo.get(line));
    };
  };

  /**
   * `keys` with the facet panel's key: the facet column and its level, or in
   * a grid the row and column columns and their levels. Mutates `keys`.
   * @param {Record<string, any>} keys @param {string | null} facetCol
   * @param {{ row: string, col: string | null } | null | undefined} grid @param {any} facetVal
   */
  const facetKeys = (keys, facetCol, grid, facetVal) => {
    if (!facetCol || facetVal == null || facetVal === '__all__') return keys;
    if (!grid || facetCol !== GRID_COL) {
      keys[facetCol] = facetVal;
      return keys;
    }
    const lv = gridLevels(facetVal);
    keys[grid.row] = lv.row;
    if (grid.col) keys[grid.col] = lv.col;
    return keys;
  };
  /** @param {unknown} v */
  const set = (v) => v != null && v !== '' && !(Array.isArray(v) && !v.length);

  /** The way a bar (horizontal), boxplot or point range (vertical) lies when `orientation` is
   * not given. @param {string} type @returns {'horizontal' | 'vertical'} */
  const defaultLie = (type) => (type === 'bar' ? 'horizontal' : 'vertical');

  /** An aggregated chart's axes: the category column, the column it aggregates (`measure`, ".count"
   * for a row count), the statistic and the way it lies. `orientation` maps nothing: the category
   * is `category` either way. A histogram's category is the bin column R adds beside x.
   * @param {Record<string, any>} c */
  const axes = (c) => {
    if (c.type === 'histogram') {
      return { category: set(c.x) ? c.x + '_bin' : null, measure: '.count', func: 'count',
               orientation: 'vertical' };
    }
    const fixed = FIXED.includes(c.type);
    const func = NS.DISTRIBUTION_TYPES.includes(c.type) ? 'mean' : (c.func || 'count');
    return { category: set(c.category) ? c.category : null,
             measure: func === 'count' ? '.count' : (set(c.value) ? c.value : ''), func,
             orientation: fixed ? null : (c.orientation || defaultLie(c.type)) };
  };

  /** The defaults that depend on the chart: the statistics of a box and a point range, and the
   * sort. A date, number or factor category keeps its own order, any other sorts by value; an unset
   * direction is descending by value and ascending otherwise. A mapping is never picked here: an
   * unset one asks for a pick (gate()). Mutates `cfg`. @param {Record<string, any>} cfg
   * @param {VizColumn[]} columns */
  const defaults = (cfg, columns) => {
    const fam = NS.familyOf(cfg.type);
    if (NS.DISTRIBUTION_TYPES.includes(cfg.type)) {
      const box = cfg.type === 'boxplot';
      if (!cfg.summary) cfg.summary = box ? 'median_q1_q3' : 'mean_se';
      if (box && !cfg.whiskers) cfg.whiskers = 'tukey';
      if (!set(cfg.sort_by)) cfg.sort_by = 'data';
    } else if (fam === 'timeline' && !set(cfg.sort_by)) {
      cfg.sort_by = 'onset';
    }
    if (fam === 'individual') return;
    if (!set(cfg.sort_by)) {
      const meta = columns.find((c) => c.name === cfg.category);
      const ordered = !!meta && (V.util.isNumeric(meta) || V.util.isTemporal(meta) ||
        (Array.isArray(meta.levels) && meta.levels.length > 0));
      cfg.sort_by = ordered ? 'data' : 'value';
    }
    if (!set(cfg.sort_dir)) cfg.sort_dir = cfg.sort_by === 'value' ? 'desc' : 'asc';
  };

  /** The settings the model and option builders read: each spec argument, its default where the
   * payload's config leaves it out, and an aggregated chart's axes (axes()). R's `derived` goes
   * beside them.
   * @param {Record<string, any>} config @param {VizColumn[]} [columns] @returns {ChartSettings} */
  const settings = (config, columns = []) => {
    const spec = /** @type {VizSpec} */ (V.spec.chart || {});
    /** @type {Record<string, any>} */
    const cfg = {};
    for (const k of Object.keys(spec)) cfg[k] = spec[k].default ?? null;
    for (const [k, v] of Object.entries(config || {})) if (v != null) cfg[k] = v;
    // A colour, facet or series column the data does not hold (a board adds
    // its Subgroup column only once a subgroup is picked) is unset, as in 0.2:
    // every row would land in one empty facet or level. So is one that is NA
    // in every row (`all_na`), which lets upstream switch the split off by
    // filling the column with NA.
    for (const k of ['color', 'facet', 'facet_row', 'series']) {
      if (!cfg[k] || !columns.length) continue;
      const col = columns.find((c) => c.name === cfg[k]);
      if (!col || col.all_na) cfg[k] = null;
    }
    // A grid: the families facet by one column holding both levels (gridKey()),
    // which the view adds to the rows. `facet_grid` keeps the two columns.
    cfg.facet_grid = cfg.facet_row ? { row: cfg.facet_row, col: cfg.facet || null } : null;
    if (cfg.facet_grid) cfg.facet = GRID_COL;
    if (NS.familyOf(cfg.type) === 'aggregated') Object.assign(cfg, axes(cfg));
    defaults(cfg, columns);
    return /** @type {ChartSettings} */ (cfg);
  };

  /** The gear's label of a spec argument. @param {string} key */
  const specLabel = (key) => {
    const arg = /** @type {VizSpec} */ (V.spec.chart || {})[key];
    return arg && arg.gear ? arg.gear.label : key;
  };

  /** Why there is no chart, in plain text. @param {string} message @returns {VizEmpty} */
  const emptyState = (message) => ({ kind: 'empty', message });

  /**
   * The empty state a config draws instead of a chart, or null when it can
   * draw.
   * @param {any[]} rows @param {VizColumn[]} columns @param {ChartSettings} cfg
   * @param {ChartDerived} derived @returns {VizEmpty | null}
   */
  const gate = (rows, columns, cfg, derived) => {
    const fam = NS.familyOf(cfg.type);
    // The settings a family cannot draw without, as [setting, spec key].
    /** @type {[string, string][]} */
    const required = cfg.type === 'histogram' ? [['x', 'x']]
      : fam === 'aggregated' ? [['category', 'category']]
      : [['x', 'x'], ['y', 'y']];
    const unset = required.filter(([k]) => !NS.hasVal(cfg[k]));
    if (unset.length) {
      return emptyState('Pick ' + unset.map(([, key]) => specLabel(key)).join(' and ') +
                        ' to plot.');
    }

    // A histogram's category is the bin column R adds beside x.
    const req = cfg.type === 'histogram' ? [[specLabel('x'), cfg.x]]
      : fam === 'aggregated'
        ? [[specLabel('category'), cfg.category],
           [specLabel('value'), cfg.measure !== '.count' ? cfg.measure : null]]
        : [['X', cfg.x], ['Y', cfg.y]];
    const avail = columns.map((c) => c.name);
    const missing = req
      .filter(([, v]) => v && !avail.includes(v))
      .map(([lbl, v]) => `${lbl} = "${v}"`);
    if (missing.length) {
      const availTxt = avail.length
        ? ' Columns available here: ' + avail.slice(0, 30).join(', ') +
          (avail.length > 30 ? ', …' : '') + '.'
        : '';
      return emptyState('Mapped column not in data: ' + missing.join(', ') + '.' + availTxt +
        ' A rename, flatten or pivot upstream may have changed the column ' +
        'name — re-pick it in the gear.');
    }

    if (rows.length === 0) return emptyState('No data to chart');

    // A band whose series R could not compute says why.
    const band = derived.band;
    if (cfg.type === 'band' && band && !band.series && band.note) {
      return emptyState(String(band.note));
    }

    return null;
  };

  /**
   * A panel's strip label: the facet value, with "(N = 7)" when show_n covers
   * facets; null for a single panel.
   * @param {any[]} rows @param {Record<string, any>} cfg @param {number} nFacets
   * @returns {(facet: string) => string | null}
   */
  const facetLabels = (rows, cfg, nFacets) => {
    const counts = NS.countOn(cfg, 'facet') ? NS.labelCounts(rows, cfg, cfg.facet) : null;
    return (fv) => (nFacets === 1 || fv === '__all__' ? null
      : (counts ? NS.withCount(fv, counts) : fv));
  };

  /** The tooltip columns of a config, less `drop` (columns the tooltip shows anyway).
   * @param {Record<string, any>} cfg @param {string[]} [drop] @returns {string[]} */
  const tooltipFields = (cfg, drop = []) => [].concat(cfg.tooltip || []).map(String)
    .filter((c) => c && c !== 'null' && c !== '(none)' && !drop.includes(c));

  Object.assign(model, { settings, defaultLie, FIXED, defaults, gate, emptyState, facetLabels,
                         tooltipFields, GRID_COL, gridKey, gridKeepsMissing, gridLevels, facetKeys,
                         facetLevels, lineCategories });
})();
