// @ts-check
/**
 * js-state spike: the UI module of viz's block views (chart, table). It loads viz's bundles as
 * they are (classic scripts beside this file) and plays the part of the
 * kit's Shiny wiring:
 *
 *   Shiny (today)                          here
 *   -------------------------------------  ---------------------------------
 *   output binding + blockr-viz:payload    request "payload", drawn by the view
 *   <id>_set  (gear settings)              host.submit(values)
 *   <id>_select (click, brush)             host.submit({ selection })
 *   <id>_counts + blockr-viz:column-counts request "counts" -> V.gear.counts()
 *   <id>_need                              nothing: every answer has the rows
 *   <id>_capture, _peek, _data             dropped in the spike
 */
import { follow } from "@blockr/core/binding";
import "./legacy-ui.js";

const here = (/** @type {string} */ file) => new URL(`./${file}`, import.meta.url).href;

/** @param {string} file */
function script(file) {
  return new Promise((resolve, reject) => {
    const s = document.createElement("script");
    s.src = here(file);
    s.onload = resolve;
    s.onerror = () => reject(new Error(`Could not load ${file}`));
    document.head.appendChild(s);
  });
}

/** @param {string} file */
function style(file) {
  const l = document.createElement("link");
  l.rel = "stylesheet";
  l.href = here(file);
  document.head.appendChild(l);
}

/** The views viz registers, by name, and the hosts of the mounted views. */
/** @type {Record<string, any>} */
export const views = {};
/** @type {Map<string, (kind: string, value: any) => void>} */
export const routes = new Map();

let loading = null;

// Loads viz once per page and points its channel to R at the hosts.
export function load() {
  if (loading) return loading;
  loading = (async () => {
    for (const f of ["legacy-ui.css", "viz-core.css", "viz-table.css", "viz-chart.css", "viz-tooltip.css", "viz-jsstate.css"]) style(f);
    // The old widgets and viz read the dark scheme from Bootstrap's attribute.
    const root = document.documentElement;
    const sync = () => root.setAttribute("data-bs-theme", root.getAttribute("data-bk-mode") === "dark" ? "dark" : "light");
    sync();
    new MutationObserver(sync).observe(root, { attributes: true, attributeFilter: ["data-bk-mode"] });

    await script("echarts.min.js");
    await script("viz-core.js");
    const w = /** @type {any} */ (window);
    const V = w.Blockr.viz;
    const register = V.binding;
    V.binding = Object.assign((/** @type {string} */ name, /** @type {string} */ view, /** @type {any} */ View, /** @type {any} */ opts) => {
      views[view] = { View, opts };
      return register(name, view, View, opts);
    }, register);
    const send = V.util.send;
    V.util.send = (/** @type {string} */ id, /** @type {string} */ kind, /** @type {any} */ value, /** @type {string} */ block) => {
      const route = routes.get(id);
      if (route) {
        route(kind, value);
        return true;
      }
      return send(id, kind, value, block);
    };
    let nonce = 0;
    V.util.select = (/** @type {string} */ id, /** @type {any} */ selection) =>
      V.util.send(id, "select", { selection, nonce: ++nonce });
    await script("viz-table.js");
    await script("viz-chart.js");
    return V;
  })();
  return loading;
}

let mounts = 0;

/**
 * The module of one view.
 * @param {string} name The view, as viz registers it ("chart", "table").
 * @returns {import("@blockr/core").BlockModule<Record<string, any>>}
 */
export function vizModule(name) {
  return {
  async render({ el, host }) {
    const V = await load();
    const out = document.createElement("div");
    out.id = `viz-${name}-${host.block}-${++mounts}`;
    out.className = "blockr-viz-output";
    out.dataset.vizView = name;
    el.replaceChildren(out);

    const scope = new V.Scope();
    const view = scope.own(new views[name].View(out, scope));
    /** @type {any} */ (out)._viz = { el: out, scope, view };
    let rev = 0;
    /** @type {any} */
    let drawn = null;
    const draw = (/** @type {boolean} */ rowsChanged) => {
      if (drawn) view.render(drawn, rowsChanged);
    };
    scope.mutate(document.documentElement, () => draw(false),
                 { attributes: true, attributeFilter: ["data-bs-theme"] });

    routes.set(out.id, (kind, value) => {
      if (kind === "set") {
        void host.submit(value.values);
      } else if (kind === "select") {
        void host.submit({ selection: value.selection });
      } else if (kind === "counts") {
        void host.request("counts", {}).then((counts) => {
          /** @type {Record<string, number>} */
          const flat = {};
          for (const [k, v] of Object.entries(/** @type {any} */ (counts) || {})) flat[k] = Array.isArray(v) ? v[0] : v;
          V.gear.counts({ id: out.id, counts: flat });
        });
      }
    });

    const payload = follow(host, "payload", {
      // The payload reads every state arg.
      reads: () => /** @type {any} */ (host.state()),
      answer(answer) {
        const text = Array.isArray(answer) ? answer[0] : answer;
        if (typeof text !== "string") return;
        drawn = JSON.parse(text);
        drawn.data_rev = ++rev;
        draw(true);
      },
      failed(error) {
        if (typeof view.error === "function") view.error(String(error));
      },
    });

    return () => {
      payload.release();
      routes.delete(out.id);
      scope.dispose();
    };
  },
  };
}
