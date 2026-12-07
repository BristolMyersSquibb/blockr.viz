// @ts-check
/**
 * A value lines field says, as it is typed, which entries draw no line:
 * `Target:4` lacks the space after the colon, `Target: four` is no number.
 * What was typed stays in the field until the value changes elsewhere, so a
 * redraw of the tray does not blank it. The same note replaces the help under
 * the field typed over the word in the titles (title-words.js).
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

  /** @param {VizArg | undefined} arg */
  const isLines = (arg) => !!arg && !!arg.gear && arg.gear.parse === 'lines' && arg.type.name === 'numbers';

  /** Why entries of `text` draw no line, or '' (also for any other field).
   * @param {VizArg | undefined} arg @param {string} text */
  V.gear.linesNote = function (arg, text) {
    if (!isLines(arg)) return '';
    /** @type {string[]} */
    const bad = [];
    V.gear.controls.parseLines(text, true, bad);
    return bad.map(why).join(' ');
  };

  /** @param {HTMLElement} el @param {HTMLInputElement} inp @param {VizRowCtx} ctx */
  V.gear.linesWarn = function (el, inp, ctx) {
    const arg = ctx.arg;
    if (!isLines(arg)) return;
    const C = V.gear.controls;
    if (!typed.has(ctx.host)) typed.set(ctx.host, {});
    const mine = /** @type {Record<string, string>} */ (typed.get(ctx.host));
    const was = mine[ctx.key];
    if (was != null && C.same(C.fromText(arg, was), ctx.value)) inp.value = was;
    const warn = document.createElement('div');
    warn.className = 'vz-template-warn vz-lines-warn';
    warn.setAttribute('role', 'status');
    const sync = () => {
      const note = V.gear.linesNote(arg, inp.value);
      mine[ctx.key] = inp.value;
      warn.hidden = !note;
      warn.textContent = note;
    };
    ctx.scope.on(inp, 'input', sync);
    sync();
    el.appendChild(warn);
  };
})();
