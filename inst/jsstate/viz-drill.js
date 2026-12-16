// @ts-check
/**
 * js-state spike: the drill. On main a click in a chart or a table with a
 * `drill_target` goes over the control channel to that filter. Here the
 * renderer asks R for the click's claim, the output request `claim`
 * (R/js-state-drill.R), and writes it into the target's state with core's
 * change_block command. Each click is one undo step, and the drill lives in
 * the target's state only: the viz block keeps no selection, as on main,
 * where a click with a target is an event.
 *
 * The target is the block that `drill_target` names, or with "auto" the one
 * drill filter (blockr.dm's drill_filter_block) on the board. A block
 * without a target keeps its click as its own selection, which filters its
 * result.
 */

/** @param {any} core */
const change = (core) => core.id("blockr.core", "change_block");

/** @param {any} reg */
const classOf = (reg) => (typeof reg === "string" ? reg.split("::").pop() : reg && reg.id);

/**
 * The block a drill writes into: the block that `name` names, or for "auto"
 * the one drill filter on the board. Null where there is none, or for
 * "auto" more than one.
 * @param {any} core
 * @param {unknown} name The block's `drill_target`.
 * @returns {string | null}
 */
export function drillTarget(core, name) {
  const t = Array.isArray(name) ? name[0] : name;
  if (typeof t !== "string" || !t.trim() || !core.store.hasBoard()) return null;
  const blocks = core.store.board().blocks;
  if (t !== "auto") return Object.hasOwn(blocks, t) ? t : null;
  const ids = Object.keys(blocks).filter((id) => classOf(blocks[id].registry_id) === "drill_filter_block");
  return ids.length === 1 ? ids[0] : null;
}

/**
 * A click of a viz block: into its drill target where it has one, else into
 * its own selection.
 * @param {any} host The renderer's host.
 * @param {any} selection The selection, null for a clear.
 */
export async function drill(host, selection) {
  const core = host.core;
  const own = core.store.board().blocks[host.block];
  const name = own && own.state ? own.state.drill_target : null;
  if (typeof (Array.isArray(name) ? name[0] : name) !== "string" || !String(name).trim()) {
    return core.commands.run(change(core), { id: host.block, state: { selection } }).catch(() => undefined);
  }
  const target = drillTarget(core, name);
  if (!target) return undefined;
  /** @type {any} */
  let claims = null;
  try {
    const answer = await host.request("claim", { selection });
    const text = Array.isArray(answer) ? answer[0] : answer;
    claims = typeof text === "string" ? JSON.parse(text) : null;
  } catch {
    claims = null;
  }
  // null holds: the target keeps what it has (a brush, a table's clear).
  if (claims === null) return undefined;
  const block = core.store.board().blocks[target];
  const state = { ...((block.state && block.state.state) || {}), columns: claims };
  return core.commands.run(change(core), { id: target, state: { state } }).catch(() => undefined);
}
