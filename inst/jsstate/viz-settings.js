// @ts-check
// js-state spike: the UI module of viz's chart and table blocks. The view and
// its gear are the block's output (viz-renderer.js), so the settings section
// holds only a pointer to the gear.

export const api = 1;

/** @type {import("@blockr/core").BlockModule<Record<string, any>>} */
export default {
  render({ el }) {
    const p = document.createElement("p");
    p.style.cssText = "margin:0;font-size:13px;opacity:.7";
    p.textContent = "Settings are in the gear on the output.";
    el.replaceChildren(p);
  },
};
