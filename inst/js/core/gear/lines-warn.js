// @ts-check
/**
 * A value lines field says, as it is typed, which entries draw no line:
 * `Target:4` lacks the space after the colon, `Target: four` is no number.
 * What was typed stays in the field until the value changes elsewhere, so a
 * redraw of the tray does not blank it.
 */
(function () {
  'use strict';
  const root = /** @type {any} */ (typeof window !== 'undefined' ? window : globalThis);
  const V = /** @type {VizNamespace} */ (root.Blockr.viz);

  /** The text of each field as typed, by host and key.
   * @type {WeakMap<object, Record<string, string>>} */
  const typed = new WeakMap();

  /** Why one entry draws no line. @param {string} p */
  const why = (p) => {
    const m = /^([^:]*\S):(\S.*)$/.exec(p);
    return m && !Number.isFinite(Number(m[1])) && Number.isFinite(Number(m[2]))
      ? 'Add a space after the colon: "' + m[1] + ': ' + m[2] + '".'
      : '"' + p + '" is not a number, so no line is drawn.';
  };

  /** @param {HTMLElement} el @param {HTMLInputElement} inp @param {VizRowCtx} ctx */
  V.gear.linesWarn = function (el, inp, ctx) {
    const arg = ctx.arg;
    if (!arg.gear || arg.gear.parse !== 'lines' || arg.type.name !== 'numbers') return;
    const C = V.gear.controls;
    if (!typed.has(ctx.host)) typed.set(ctx.host, {});
    const mine = /** @type {Record<string, string>} */ (typed.get(ctx.host));
    const was = mine[ctx.key];
    if (was != null && C.same(C.fromText(arg, was), ctx.value)) inp.value = was;
    const warn = document.createElement('div');
    warn.className = 'vz-template-warn vz-lines-warn';
    warn.setAttribute('role', 'status');
    const sync = () => {
      /** @type {string[]} */
      const bad = [];
      C.parseLines(inp.value, true, bad);
      mine[ctx.key] = inp.value;
      warn.hidden = !bad.length;
      warn.textContent = bad.map(why).join(' ');
    };
    ctx.scope.on(inp, 'input', sync);
    sync();
    el.appendChild(warn);
  };
})();
