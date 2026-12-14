// @ts-check
/**
 * The module that blockr.assistant loads as `assistant` of blockr.viz. Its
 * capture() gives the assistant's tool view_block a picture of a chart as the
 * browser draws it: the titles, every panel, the legend and the caption, as
 * the chart's picture() composes them for the downloads (js/chart/export.js).
 *
 * The assistant mounts the block's output in `el`, off screen, and calls
 * capture(). It resolves with { png, width, height }, png a data URL, with
 * { text } for a chart that draws only its empty state, or with null where
 * the output is no chart, as for a table.
 */

const WAIT_MS = 15000;
const FINISH_MS = 2000;

/** @param {number} ms */
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

/**
 * The view that viz mounted in `el` once it has drawn, or null where `el`
 * holds an output that is no viz view.
 * @param {HTMLElement} el @param {AbortSignal | undefined} signal
 */
async function drawnView(el, signal) {
  const start = Date.now();
  while (Date.now() - start < WAIT_MS) {
    if (signal && signal.aborted) throw signal.reason;
    const out = /** @type {any} */ (el.querySelector(".blockr-viz-output"));
    const view = out && out._viz && out._viz.view;
    if (view) {
      if (out.dataset.vizView !== "chart") return { name: out.dataset.vizView, view };
      // An empty state draws no panel, only its message.
      if (view._blank) return { name: "chart", view, empty: true };
      if (Array.isArray(view._slots) && view._slots.some((/** @type {any} */ s) => s.chart)) return { name: "chart", view };
    } else if (el.childElementCount > 0 && !out && Date.now() - start > 3000) {
      // Another renderer drew the output.
      return null;
    }
    await sleep(100);
  }
  throw new Error("the chart did not draw within 15 seconds");
}

/**
 * Resolves once each panel says it finished rendering, its animation
 * included, or after FINISH_MS for a panel that finished before we listened.
 * @param {any} view
 */
function finished(view) {
  const charts = view._slots.filter((/** @type {any} */ s) => s.chart).map((/** @type {any} */ s) => s.chart);
  const each = charts.map((/** @type {any} */ chart) => new Promise((resolve) => {
    const done = () => { chart.off("finished", done); resolve(undefined); };
    chart.on("finished", done);
  }));
  return Promise.race([Promise.all(each), sleep(FINISH_MS)]);
}

/** The first background that the page paints, from the body up. */
function pageBackground() {
  const clear = (/** @type {string} */ c) => !c || c === "transparent" || c === "rgba(0, 0, 0, 0)";
  for (const el of [document.body, document.documentElement]) {
    const c = getComputedStyle(el).backgroundColor;
    if (!clear(c)) return c;
  }
  return document.documentElement.getAttribute("data-bs-theme") === "dark" ? "#1e1e1e" : "#ffffff";
}

export default {
  /**
   * @param {HTMLElement} el
   * @param {{ block: string, signal?: AbortSignal }} context
   */
  async capture(el, context) {
    const found = await drawnView(el, context && context.signal);
    if (!found || found.name !== "chart") return null;
    if (found.empty) {
      const message = (found.view.chartGrid.textContent || "").trim();
      return { text: `The chart draws no plot, only its empty state${message ? `: "${message}"` : ""}. Its settings or its data leave nothing to plot.` };
    }
    await finished(found.view);
    const V = /** @type {any} */ (window).Blockr.viz;
    // The picture's background is that of the chart's frame, white where the
    // frame has none, and its text takes the theme's colours. Off the card,
    // the frame has none, so a dark theme wrote light text on white: give the
    // frame the page's background while the picture is taken.
    const frame = found.view.frame && found.view.frame.el;
    const before = frame ? frame.style.backgroundColor : "";
    if (frame) frame.style.backgroundColor = pageBackground();
    try {
      return await V.chart.picture(found.view, { pixelRatio: 1 });
    } finally {
      if (frame) frame.style.backgroundColor = before;
    }
  },
};
