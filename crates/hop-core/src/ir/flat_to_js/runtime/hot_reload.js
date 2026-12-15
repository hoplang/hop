// @flow strict

import { inspectScope } from "./scopes.js";

/*::
import type { Scope, ScopeInfo } from "./scopes.js";
type Snapshot = {
  readonly states: Map<number, unknown>,
  readonly children: Map<string, Snapshot>,
};
*/

function snapshot(info /*: ScopeInfo */) /*: Snapshot | null */ {
  const states /*: Map<number, unknown> */ = new Map();
  for (const state of info.states) states.set(state.site, state.value);
  const children /*: Map<string, Snapshot> */ = new Map();
  for (const sub of info.subScopes) {
    const subInfo = inspectScope(sub);
    const node = snapshot(subInfo);
    const step = subInfo.step;
    if (node !== null && step !== null) {
      children.set(JSON.stringify([step.kind, step.site, step.id, step.occurrence]), node);
    }
  }
  return states.size > 0 || children.size > 0 ? { states, children } : null;
}

export class HotReload {
  root /*: Snapshot | null */ = null;
  /*:: readonly */ nodes /*: Map<Scope, Snapshot | null> */ = new Map();

  load/*:: <T> */(previous /*: Scope | null */, render /*: () => T */) /*: T */ {
    this.root = previous !== null ? snapshot(inspectScope(previous)) : null;
    const rendered = render();
    this.root = null;
    this.nodes.clear();
    return rendered;
  }

  state/*:: <T> */(scope /*: Scope */, site /*: number */) /*: T | void */ {
    if (this.root === null) return undefined;
    return this.nodeOf(scope)?.states.get(site) /*:: as any */; // flowlint-line unclear-type:off
  }

  nodeOf(scope /*: Scope */) /*: Snapshot | null */ {
    const known = this.nodes.get(scope);
    if (known !== undefined) return known;
    const { step, parent } = inspectScope(scope);
    const node =
      step === null || parent === null
        ? this.root
        : (this.nodeOf(parent)?.children.get(JSON.stringify([step.kind, step.site, step.id, step.occurrence])) ?? null);
    this.nodes.set(scope, node);
    return node;
  }
}
