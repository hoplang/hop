// @flow strict

import { read, write, signal, lazyComputation, eagerComputation, joinComputation, disposeComputation } from "./signals.js";
import { COUNT, ROOT } from "./probes.js";

/*::
import type { Computed, Tracked, Writable } from "./signals.js";

export type Key = string | number;
type Step =
  | { readonly kind: 0, readonly site: number }
  | { readonly kind: 1, readonly site: number, readonly arm: number }
  | { readonly kind: 2, readonly site: number, readonly key: Key, readonly occurrence: number }
  | { readonly kind: 3, readonly site: number, readonly lambda: number };
export opaque type Scope = {
  readonly parentScope: Scope | null,
  readonly subScopes: Set<Scope>,
  readonly step: Step | null,
  readonly computations: Array<Computed<unknown>>,
  readonly states: Array<{ readonly site: number, readonly signal: Tracked<unknown> }>,
  readonly onDispose: Array<() => void>,
};
export type ScopeInfo = {
  readonly parent: Scope | null,
  readonly step: {
    readonly kind: number,
    readonly site: number,
    readonly id: Key,
    readonly occurrence: number,
  } | null,
  readonly subScopes: ReadonlyArray<Scope>,
  readonly states: ReadonlyArray<{ readonly site: number, readonly value: unknown }>,
};
*/

export const CALL = 0;
export const ARM = 1;
export const ITERATION = 2;
export const APPLY = 3;

function createScope(parentScope /*: Scope | null */, step /*: Step | null */) /*: Scope */ {
  const scope /*: Scope */ = { parentScope, subScopes: new Set(), step, computations: [], states: [], onDispose: [] };
  parentScope?.subScopes.add(scope);
  return scope;
}

export function createRootScope/*:: <T> */(
  fn /*: (scope: Scope) => T */,
) /*: { readonly scope: Scope, readonly value: T, dispose(): void } */ {
  const scope = createScope(null, null);
  ROOT(scope);
  return { scope, value: fn(scope), dispose: () => disposeScope(scope) };
}

export function inspectScope(scope /*: Scope */) /*: ScopeInfo */ {
  const step = scope.step;
  return {
    parent: scope.parentScope,
    step:
      step === null
        ? null
        : {
            kind: step.kind,
            site: step.site,
            id: step.kind === ARM ? step.arm : step.kind === APPLY ? step.lambda : step.kind === ITERATION ? step.key : 0,
            occurrence: step.kind === ITERATION ? step.occurrence : 0,
          },
    subScopes: [...scope.subScopes],
    states: scope.states.map((state) => ({ site: state.site, value: read(state.signal) })),
  };
}

export function createCallScope(parent /*: Scope */, site /*: number */) /*: Scope */ {
  return createScope(parent, { kind: CALL, site });
}

export function createArmScope(parent /*: Scope */, site /*: number */, arm /*: number */) /*: Scope */ {
  return createScope(parent, { kind: ARM, site, arm });
}

function disposeScope(scope /*: Scope */) /*: void */ {
  scope.parentScope?.subScopes.delete(scope);
  scope.subScopes.forEach(disposeScope);
  const computations = scope.computations;
  for (let i = 0; i < computations.length; i++) disposeComputation(computations[i]);
  for (let i = 0; i < scope.onDispose.length; i++) scope.onDispose[i]();
}

export function each/*:: <T, R> */(
  parent /*: Scope */,
  site /*: number */,
  array /*: ReadonlyArray<T> */,
  key /*: ((item: T) => Key) | null */,
  body /*: (scope: Scope, item: T) => R */,
) /*: Array<R> */ {
  const occurrences /*: Map<Key, number> */ = new Map();
  const results /*: Array<R> */ = [];
  for (let i = 0; i < array.length; i++) {
    const item = array[i];
    const id = key ? key(item) : i;
    const occurrence = occurrences.get(id) ?? 0;
    occurrences.set(id, occurrence + 1);
    results.push(body(createScope(parent, { kind: ITERATION, site, key: id, occurrence }), item));
  }
  return results;
}

export function storeState/*:: <T> */(scope /*: Scope */, site /*: number */, value /*: T */) /*: Writable<T> */ {
  const stored = signal(value);
  scope.states.push({ site, signal: stored });
  return stored;
}

export function onDispose(scope /*: Scope */, fn /*: () => void */) /*: void */ {
  scope.onDispose.push(fn);
}

export function memo/*:: <T> */(scope /*: Scope */, sources /*: ReadonlyArray<Tracked<unknown>> */, fn /*: () => T */) /*: Tracked<T> */ {
  const node = lazyComputation(sources, fn);
  scope.computations.push(node);
  return node;
}

export function effect/*:: <T> */(
  scope /*: Scope */,
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  fn /*: (last: T | void) => T */,
) /*: void */ {
  scope.computations.push(eagerComputation(sources, fn));
}

export function join/*:: <T> */(scope /*: Scope */, outer /*: Tracked<Tracked<T>> */) /*: Tracked<T> */ {
  const node = joinComputation(outer);
  scope.computations.push(node);
  return node;
}

export function branch/*:: <F, R> */(
  scope /*: Scope */,
  site /*: number */,
  kind /*: typeof ARM | typeof APPLY */,
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Readonly<[number, F, ReadonlyArray<unknown>]> */,
  make /*: (scope: Scope, fn: F, inputs: ReadonlyArray<Tracked<unknown>>) => R */,
) /*: Tracked<R> */ {
  let live /*: { readonly id: number, readonly inputs: ReadonlyArray<Writable<unknown>>, readonly scope: Scope, readonly output: R } | null */ = null;
  const node = eagerComputation/*:: <R> */(sources, () => {
    const selected = select();
    const id = selected[0];
    const values = selected[2];
    const last = live;
    if (last !== null && id === last.id) {
      const inputs = last.inputs;
      for (let i = 0; i < inputs.length; i++) write(inputs[i], values[i]);
      return last.output;
    }
    if (last !== null) disposeScope(last.scope);
    const inputs /*: Array<Writable<unknown>> */ = [];
    for (let i = 0; i < values.length; i++) inputs.push(signal(values[i]));
    const arm = createScope(scope, kind === ARM ? { kind: ARM, site, arm: id } : { kind: APPLY, site, lambda: id });
    const output = make(arm, selected[1], inputs);
    live = { id, inputs, scope: arm, output };
    return output;
  });
  scope.computations.push(node);
  return node;
}

export function loop/*:: <T, R> */(
  scope /*: Scope */,
  site /*: number */,
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: Tracked<(item: T) => Key> | null */,
  body /*: (scope: Scope, item: Tracked<T>) => R */,
) /*: Tracked<ReadonlyArray<R>> */ {
  let items /*: Map<Key, Array<{ readonly value: Writable<T>, readonly scope: Scope, readonly result: R }>> */ = new Map();
  const node = eagerComputation/*:: <ReadonlyArray<R>> */(key ? [array, key] : [array], () => {
    const next /*: typeof items */ = new Map();
    const results /*: Array<R> */ = [];
    const keyOf = key ? read(key) : null;
    const values = read(array);
    for (let i = 0; i < values.length; i++) {
      const value = values[i];
      const id = keyOf ? keyOf(value) : i;
      const same = next.get(id);
      let item = items.get(id)?.shift();
      if (item) {
        COUNT("loop item_reused");
        write(item.value, value);
      } else {
        COUNT("loop item_created");
        const tracked = signal(value);
        const iteration = createScope(scope, {
          kind: ITERATION,
          site,
          key: id,
          occurrence: same ? same.length : 0,
        });
        item = { value: tracked, scope: iteration, result: body(iteration, tracked) };
      }
      if (same) same.push(item);
      else next.set(id, [item]);
      results.push(item.result);
    }
    for (const rest of items.values()) {
      for (let i = 0; i < rest.length; i++) {
        COUNT("loop item_disposed");
        disposeScope(rest[i].scope);
      }
    }
    items = next;
    return results;
  });
  scope.computations.push(node);
  return node;
}
