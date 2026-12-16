// @ts-check
/**
 * js-state spike: the renderer of viz's outputs. The output holds the
 * payload that the view draws (R/zzz-js-state.R, viz_output()). It mounts
 * viz's view for the output's view and plays the part of the kit's Shiny
 * wiring (viz-module.js loads viz and routes its channel to R):
 *
 *   <id>_set, <id>_select    change_block on the block's state, through core
 *   <id>_counts              the output request "counts"
 *   <id>_need, _capture, ... nothing in the spike
 */
import { load, routes, views } from "./viz-module.js";
import { drill } from "./viz-drill.js";

export const api = 1;

let mounts = 0;

/** @type {import("@blockr/core").OutputModule} */
export default {
  async render({ el, host }) {
    const V = await load();
    const core = host.core;
    const change = core.id("blockr.core", "change_block");
    /** @param {Record<string, any>} state */
    const edit = (state) => core.commands.run(change, { id: host.block, state }).catch(() => undefined);

    /** @type {any} */
    let mounted = null;
    let rev = 0;

    const mount = (/** @type {string} */ name) => {
      if (mounted && mounted.name === name) return mounted;
      if (mounted) {
        routes.delete(mounted.out.id);
        mounted.scope.dispose();
      }
      const out = document.createElement("div");
      out.id = `viz-${name}-${host.block}-${++mounts}`;
      out.className = "blockr-viz-output";
      out.dataset.vizView = name;
      el.replaceChildren(out);
      const scope = new V.Scope();
      const view = scope.own(new views[name].View(out, scope));
      /** @type {any} */ (out)._viz = { el: out, scope, view };
      const m = { name, out, scope, view, own: true, drawn: /** @type {any} */ (null) };
      scope.mutate(document.documentElement, () => { if (m.drawn) view.render(m.drawn, false); },
                   { attributes: true, attributeFilter: ["data-bs-theme"] });
      routes.set(out.id, (kind, value) => {
        // A table of a block that is no viz block shows its defaults.
        if ((kind === "set" || kind === "select") && !m.own) return;
        if (kind === "set") {
          void edit(value.values);
        } else if (kind === "select") {
          void drill(host, value.selection);
        } else if (kind === "counts") {
          void host.request("counts", {}).then((counts) => {
            /** @type {Record<string, number>} */
            const flat = {};
            for (const [k, v] of Object.entries(/** @type {any} */ (counts) || {})) flat[k] = Array.isArray(v) ? v[0] : v;
            V.gear.counts({ id: out.id, counts: flat });
          }, () => undefined);
        }
      });
      mounted = m;
      return m;
    };

    const draw = () => {
      const output = /** @type {any} */ (host.output());
      const name = output && (Array.isArray(output.view) ? output.view[0] : output.view);
      const text = output && (Array.isArray(output.payload) ? output.payload[0] : output.payload);
      if (!name || typeof text !== "string" || !text) return;
      const m = mount(name);
      m.own = (Array.isArray(output.own) ? output.own[0] : output.own) !== false;
      const payload = JSON.parse(text);
      payload.data_rev = ++rev;
      m.drawn = payload;
      m.view.render(payload, true);
    };

    draw();
    const off = host.on("output", draw);
    return () => {
      off();
      if (mounted) {
        routes.delete(mounted.out.id);
        mounted.scope.dispose();
      }
    };
  },
};
