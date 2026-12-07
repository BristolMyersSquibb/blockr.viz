// @ts-check
/**
 * Chart block: the chart as one picture. picture() composes the titles,
 * every panel at its place in the grid, the legend band and the caption on
 * one canvas. The view sends it to R when the reader opens the download
 * control; the capture service draws a chart R asks for in a hidden host
 * and answers with it.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);
  const NS = V.chart;

  /** The bands' plain text. @param {VizTitles | null | undefined} titles
   * @returns {Record<string, string>} */
  const titleText = (titles) => Object.fromEntries(['title', 'subtitle', 'caption']
    .map((k) => [k, String((titles && /** @type {any} */ (titles)[k] &&
                            /** @type {any} */ (titles)[k].text) || '')]));

  /** A function that breaks a text block into lines at the picture width:
   * newlines first, then word wrap.
   * @param {number} W @param {number} pad @param {(font: string) => (s: string) => number} measureFont */
  const lineWrapper = (W, pad, measureFont) => {
    /** @param {{ text: string, font: string, color: string }} b */
    return (b) => {
      const width = measureFont(b.font);
      const lines = [];
      for (const src of String(b.text).split(/\r?\n/)) {
        let cur = '';
        for (const w of src.split(/[^\S\u00a0]+/).filter(Boolean)) {
          const cand = cur ? cur + ' ' + w : w;
          if (cur && width(cand) > W - 2 * pad) {
            lines.push(cur);
            cur = w;
          } else {
            cur = cand;
          }
        }
        lines.push(cur);
      }
      const px = parseFloat((b.font.match(/(\d+(?:\.\d+)?)px/) || ['', '13'])[1]);
      return { lines, lineH: Math.round(px * 1.4) };
    };
  };

  /** Everything the picture is laid out from: the wrapped title and caption
   * blocks, the band heights, the legend's place, the canvas size, the background.
   * @param {ChartView} view @param {DOMRect} gridR @param {number} pr */
  const exportContext = (view, gridR, pr) => {
    const frame = view.frame;
    const text = titleText(view.derived.titles);
    const pad = 12;
    // Text styles come from the live bands, so the picture follows the theme.
    /** @param {Element} el @param {string} fb */
    const fontOf = (el, fb) => {
      const cs = getComputedStyle(el);
      if (!cs.fontSize) return fb + ' ' + view._ink.face;
      return (cs.fontStyle === 'italic' ? 'italic ' : '') + cs.fontWeight + ' ' + cs.fontSize +
        ' ' + cs.fontFamily;
    };
    /** @param {Element} el @param {string} fb */
    const colorOf = (el, fb) => getComputedStyle(el).color || fb;
    const W = Math.round(gridR.width);
    const wrapLines = lineWrapper(W, pad, (font) => view._measureFont(font));
    /** @param {string} key @param {Element} el @param {string} font @param {string} color */
    const block = (key, el, font, color) => {
      if (!text[key]) return null;
      const b = { text: text[key], font: fontOf(el, font), color: colorOf(el, color) };
      return { ...b, ...wrapLines(b) };
    };
    const top = /** @type {any[]} */ ([block('title', frame.titleEl, '600 15px', '#1f2937'),
                                       block('subtitle', frame.subEl, '13px', '#6b7280')])
      .filter(Boolean);
    const cap = block('caption', frame.capEl, 'italic 11px', '#6b7280');
    // The gap under the titles is the panel grid's own top padding, as on
    // screen (chart.css --vz-gap-head).
    const topH = top.length
      ? pad + top.reduce((a, b) => a + b.lines.length * b.lineH, 0) : pad / 2;
    const capH = cap ? 6 + cap.lines.length * cap.lineH + pad : pad;
    const legendEl = view.legend.el;
    const legR = legendEl.offsetParent !== null ? legendEl.getBoundingClientRect() : null;
    const legH = legR ? legR.height : 0;
    const legTop = !!legR && legendEl.classList.contains('vz-chart-legend--top');
    const H = Math.round(topH + gridR.height + legH + capH);

    let bg = getComputedStyle(frame.el).backgroundColor;
    if (!bg || bg === 'transparent' || bg === 'rgba(0, 0, 0, 0)') bg = '#ffffff';
    return { pad, W, H, pr, gridR, fontOf, colorOf, top, cap, topH, legendEl, legR, legH, legTop, bg };
  };

  /** Each panel's bitmap, loaded; a panel whose picture fails is null.
   * @param {any[]} slots @param {number} pr @returns {Promise<any[]>} */
  const panelBitmaps = (slots, pr) => Promise.all(slots.map((/** @type {any} */ s) =>
    new Promise((resolve) => {
      const im = new Image();
      im.onload = () => resolve({ im, slot: s });
      im.onerror = () => resolve(null);
      im.src = s.chart.getDataURL({
        pixelRatio: pr, backgroundColor: 'transparent', excludeComponents: ['toolbox']
      });
    })));

  /** A wrapped text block from `y`; returns the y below it.
   * @param {CanvasRenderingContext2D} ctx @param {any} b @param {number} x @param {number} y */
  const paintBlock = (ctx, b, x, y) => {
    ctx.font = b.font;
    ctx.fillStyle = b.color;
    ctx.textBaseline = 'top';
    for (const ln of b.lines) {
      ctx.fillText(ln, x, y);
      y += b.lineH;
    }
    return y;
  };

  /** An element's box inside its padding, from its rect.
   * @param {Element} el @param {{ left: number, top: number, width: number, height: number }} r */
  const contentBox = (el, r) => {
    const cs = getComputedStyle(el);
    const pl = parseFloat(cs.paddingLeft) || 0, pr = parseFloat(cs.paddingRight) || 0;
    const pt = parseFloat(cs.paddingTop) || 0, pb = parseFloat(cs.paddingBottom) || 0;
    return { left: r.left + pl, top: r.top + pt, width: Math.max(0, r.width - pl - pr),
             height: Math.max(0, r.height - pt - pb) };
  };

  /** Every panel at its place in the grid, with its facet label.
   * @param {CanvasRenderingContext2D} ctx @param {any} k @param {any[]} panels */
  const paintPanels = (ctx, k, panels) => {
    const { gridR, fontOf, colorOf, topH, legH, legTop } = k;
    const y = topH + (legTop ? legH : 0);
    for (const p of panels) {
      if (!p) continue;
      const r = p.slot.chartDiv.getBoundingClientRect();
      const x0 = r.left - gridR.left;
      const y0 = y + (r.top - gridR.top);
      if (p.slot.labelEl) {
        const el = p.slot.labelEl;
        const lr = el.getBoundingClientRect();
        const box = contentBox(el, lr);
        let text = el.textContent || '';
        if (getComputedStyle(el).textTransform === 'uppercase') text = text.toUpperCase();
        ctx.font = fontOf(el, '600 11px');
        ctx.fillStyle = colorOf(el, '#6b7280');
        ctx.textBaseline = 'top';
        ctx.textAlign = 'center';
        ctx.fillText(text, box.left - gridR.left + box.width / 2, y + (box.top - gridR.top) + 2);
        ctx.textAlign = 'left';
      }
      ctx.drawImage(p.im, x0, y0, r.width, r.height);
    }
  };

  /** Cut `t` with "…" until it fits `w`. @param {string} t @param {number} w
   * @param {(s: string) => number} width */
  const cut = (t, w, width) => {
    if (width(t) <= w) return t;
    while (t.length > 1 && width(t + '\u2026') > w) t = t.slice(0, -1);
    return t.trimEnd() + '\u2026';
  };

  /** A panel grid's strips where they are on screen: a column strip centred
   * on its panels' top edge, wrapped onto three lines at most; a row header on
   * one line from the left, its column name in the name's own font and colour.
   * @param {CanvasRenderingContext2D} ctx @param {any} k @param {ChartView} view */
  const paintStrips = (ctx, k, view) => {
    const { gridR, fontOf, colorOf, topH, legH, legTop } = k;
    const y = topH + (legTop ? legH : 0);
    ctx.textBaseline = 'top';
    for (const el of view._stripEls || []) {
      const r = el.getBoundingClientRect();
      if (!r.width || !r.height) continue;
      const cs = getComputedStyle(el);
      const font = fontOf(el, '600 12px');
      // Inside the padding: a row header's starts on the title's edge, a
      // column label's centres on its plot.
      const b = contentBox(el, r);
      const x0 = b.left - gridR.left, y0 = y + (b.top - gridR.top);
      const width = view._measureFont(font);
      if (el.classList.contains('vz-chart-strip--row')) {
        const nameEl = el.querySelector('.vz-chart-strip__name');
        const name = nameEl ? nameEl.textContent || '' : '';
        const value = (el.lastChild && el.lastChild.textContent) || '';
        const top = y0;
        ctx.textAlign = 'left';
        let x = x0;
        if (nameEl && name) {
          const nf = fontOf(nameEl, '400 13px');
          ctx.font = nf;
          ctx.fillStyle = colorOf(nameEl, '#6b7280');
          ctx.fillText(name, x, top);
          x += view._measureFont(nf)(name);
        }
        ctx.font = font;
        ctx.fillStyle = colorOf(el, '#111827');
        ctx.fillText(cut(value, Math.max(0, x0 + b.width - x), width), x, top);
        continue;
      }
      let text = el.textContent || '';
      if (cs.textTransform === 'uppercase') text = text.toUpperCase();
      const wrap = lineWrapper(b.width, 0, (f) => view._measureFont(f))({ text, font, color: '' });
      const lines = wrap.lines.slice(0, 3);
      if (wrap.lines.length > 3) lines[2] = wrap.lines.slice(2).join(' ');
      const shown = lines.map((ln) => cut(ln, b.width, width));
      const lineH = parseFloat(cs.lineHeight) || wrap.lineH;
      ctx.font = font;
      ctx.fillStyle = colorOf(el, '#6b7280');
      ctx.textAlign = 'center';
      shown.forEach((ln, i) =>
        ctx.fillText(ln, x0 + b.width / 2, y0 + b.height - (shown.length - i) * lineH));
    }
    ctx.textAlign = 'left';
  };

  /** A `shape` chip's marker, its 10 x 10 path scaled to where its swatch is on screen.
   * @param {CanvasRenderingContext2D} ctx @param {any} k @param {HTMLElement} chip @param {number} bandY */
  const paintShape = (ctx, k, chip, bandY) => {
    const sw = chip.querySelector('.vz-chart-legend-shape');
    const d = NS.SHAPE_PATHS[chip.dataset.shape || ''];
    if (!sw || !d || typeof Path2D !== 'function') return;
    const sr = sw.getBoundingClientRect();
    ctx.save();
    ctx.translate(sr.left - k.gridR.left, bandY + (sr.top - k.legR.top));
    ctx.scale(sr.width / 10, sr.height / 10);
    ctx.fillStyle = k.colorOf(chip, '#333');
    ctx.fill(new Path2D(d));
    ctx.restore();
  };

  /** Legend chips where they are on screen; a dimmed chip keeps its opacity.
   * @param {CanvasRenderingContext2D} ctx @param {any} k */
  const paintLegend = (ctx, k) => {
    const { gridR, fontOf, colorOf, topH, legendEl, legR, legTop } = k;
    const bandY = legTop ? topH : topH + gridR.height;
    /** @param {Element} el2 */
    const drawLabel = (el2) => {
      const r2 = el2.getBoundingClientRect();
      ctx.font = fontOf(el2, '11px');
      ctx.fillStyle = colorOf(el2, '#333');
      ctx.textBaseline = 'middle';
      ctx.fillText(el2.textContent || '', r2.left - gridR.left,
                   bandY + (r2.top - legR.top) + r2.height / 2);
    };
    for (const child of Array.from(legendEl.children)) {
      const alpha = parseFloat(getComputedStyle(/** @type {Element} */ (child)).opacity || '1');
      ctx.globalAlpha = Number.isFinite(alpha) ? alpha : 1;
      const sw = /** @type {Element} */ (child).querySelector('.vz-chart-legend-swatch');
      if (sw) {
        const sr = sw.getBoundingClientRect();
        const swCs = getComputedStyle(sw);
        ctx.fillStyle = swCs.backgroundColor || '#999';
        const sx = sr.left - gridR.left, sy = bandY + (sr.top - legR.top);
        // A dot is round, a square and a line have small corners.
        const rad = Math.min(parseFloat(swCs.borderTopLeftRadius) || 0, sr.width / 2, sr.height / 2);
        if (rad > 0 && typeof ctx.roundRect === 'function') {
          ctx.beginPath();
          ctx.roundRect(sx, sy, sr.width, sr.height, rad);
          ctx.fill();
        } else {
          ctx.fillRect(sx, sy, sr.width, sr.height);
        }
        if (sw.nextElementSibling) drawLabel(sw.nextElementSibling);
      } else if (/** @type {HTMLElement} */ (child).dataset.shape) {
        paintShape(ctx, k, /** @type {HTMLElement} */ (child), bandY);
        const label = /** @type {Element} */ (child).lastElementChild;
        if (label) drawLabel(label);
      } else {
        drawLabel(/** @type {Element} */ (child));
      }
    }
    ctx.globalAlpha = 1;
    ctx.textBaseline = 'top';
  };

  /** The bands and the panels on one canvas, or null without a 2d context.
   * @param {any} k @param {any[]} panels @param {ChartView} view
   * @returns {HTMLCanvasElement | null} */
  const composeCanvas = (k, panels, view) => {
    const { W, H, pr, bg, legR, cap } = k;
    const canvas = document.createElement('canvas');
    canvas.width = W * pr;
    canvas.height = H * pr;
    const ctx = canvas.getContext('2d');
    if (!ctx) return null;
    ctx.scale(pr, pr);
    ctx.fillStyle = bg;
    ctx.fillRect(0, 0, W, H);
    let y = k.pad;
    for (const b of k.top) y = paintBlock(ctx, b, k.pad, y);
    paintPanels(ctx, k, panels);
    paintStrips(ctx, k, view);
    if (legR) paintLegend(ctx, k);
    if (cap) paintBlock(ctx, cap, k.pad, k.topH + k.gridR.height + k.legH + 6);
    return canvas;
  };

  /**
   * The chart as one picture, at `pixelRatio` (else R's capture_ratio).
   * Rejects when nothing is drawn or the grid has no size.
   * @param {ChartView} view @param {{ pixelRatio?: number }} [opts]
   * @returns {Promise<VizPicture>}
   */
  const picture = (view, opts = {}) => {
    const slots = view._slots.filter((s) => s.chart);
    if (!slots.length) return Promise.reject(new Error('the chart has nothing drawn'));
    const gridR = view.chartGrid.getBoundingClientRect();
    if (!gridR.width || !gridR.height) return Promise.reject(new Error('the chart has no size'));
    const pr = opts.pixelRatio || view.derived.capture_ratio || 2;
    const k = exportContext(view, gridR, pr);
    return panelBitmaps(slots, pr).then((panels) => {
      const canvas = composeCanvas(k, panels, view);
      if (!canvas) throw new Error('the browser cannot draw the picture');
      return { png: canvas.toDataURL('image/png'), width: k.W, height: k.H };
    });
  };

  // Capture service: R asks for a picture of a block at a given box
  // (`blockr-viz:capture`: the payload plus `req`, `width`, `height`); a
  // fresh view draws it in a host core/capture.js parks off screen.

  // The capture view draws still, so a panel is complete when ECharts says
  // it finished rendering. A panel that never says so (a host the browser
  // does not lay out) is taken after this long.
  const FINISH_MS = 3000;
  let captureSeq = 0;

  /** Resolves when every panel has finished rendering; at once for an empty
   * state. @param {ChartView} view @param {VizScope} scope @returns {Promise<void>} */
  const whenDrawn = (view, scope) => {
    const charts = view._slots.filter((s) => s.chart).map((s) => s.chart);
    /** @param {any} chart @returns {Promise<void>} */
    const finished = (chart) => new Promise((resolve) => chart.on('finished', () => resolve()));
    const late = new Promise((resolve) => scope.timeout(() => resolve(undefined), FINISH_MS));
    return Promise.race([Promise.all(charts.map(finished)), late]).then(() => {});
  };

  /** @param {ChartViewClass} View @param {ChartCaptureMessage} msg @returns {Promise<VizPicture>} */
  const capturePicture = (View, msg) => {
    const scope = new V.Scope();
    const p = V.capture({
      width: msg.width, height: msg.height,
      draw: (/** @type {HTMLElement} */ host) => new Promise((resolve, reject) => {
        const el = host.appendChild(document.createElement('div'));
        el.id = 'vz-capture-chart-' + (++captureSeq);
        el.style.cssText = 'width:' + msg.width + 'px;height:' + msg.height + 'px;';
        const view = scope.own(new View(el, scope, { still: true }));
        // The board's theme first, so the view draws at once (view.js).
        Promise.resolve(NS.themeReady(msg.derived))
          .then(() => {
            view.render(msg);
            return whenDrawn(view, scope);
          })
          .then(() => picture(view, { pixelRatio: msg.ratio }))
          .then(resolve, reject);
      })
    });
    return p.finally(() => scope.dispose());
  };

  /** Register the capture service's message for the chart's views.
   * @param {ChartViewClass} View */
  const registerCapture = (View) => {
    const shiny = root.Shiny;
    if (!shiny || typeof shiny.addCustomMessageHandler !== 'function') return;
    shiny.addCustomMessageHandler('blockr-viz:capture', (/** @type {ChartCaptureMessage} */ msg) =>
      V.captureReply(msg.req, capturePicture(View, msg)));
  };

  Object.assign(NS, { picture, titleText, registerCapture });
})();
