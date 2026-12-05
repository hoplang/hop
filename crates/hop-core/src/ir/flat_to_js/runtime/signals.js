// @flow strict

import { ASSERT, COUNT, ROOT } from "./probes.js";

/*::
interface Settled<out T> {
  readonly value: T;
  readonly observers: Array<Observer<unknown>>;
  deadObserverCount: number;
  readonly state: 0;
}
type Observable<out T> = Settled<T> | Observer<T>;
type ComputationState = 0 | 1 | 2 | 3;
interface Observer<out T> {
  readonly value: T;
  readonly observers: Array<Observer<unknown>>;
  deadObserverCount: number;
  state: ComputationState;
  readonly eager: boolean;
  readonly id: number;
  readonly sources: ReadonlyArray<Observable<unknown>>;
  readonly fixed: number;
  run(): boolean;
}
export opaque type Tracked<out T> = Observable<T>;
export type Key = string | number;
type Step =
  | { readonly kind: 0, readonly site: number }
  | { readonly kind: 1, readonly site: number, readonly arm: number }
  | { readonly kind: 2, readonly site: number, readonly key: Key, readonly occurrence: number }
  | { readonly kind: 3, readonly site: number, readonly lambda: number };
type Scope = {
  readonly parent: Scope | null,
  readonly step: Step | null,
  readonly children: Set<Scope>,
  readonly computations: Array<Observer<unknown>>,
  readonly cells: Array<{ readonly site: number, readonly signal: Settled<unknown> }>,
};
export opaque type Writable<T>: Tracked<T> = Signal<T>;
*/

const CLEAN = 0;
const CHECK = 1;
const DIRTY = 2;
const DEAD = 3;

const CALL = 0;
export const ARM = 1;
const ITERATION = 2;
export const APPLY = 3;

let currentScope /*: Scope | null */ = null;
const queue /*: Array<Observer<unknown>> */ = [];
let sorted = true;
let nextId = 0;

class Signal/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  /*:: readonly */ state /*: typeof CLEAN */ = CLEAN;

  constructor(value /*: T */) {
    this.value = value;
  }
}

class Computation/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  state /*: ComputationState */ = DIRTY;
  
  /*:: readonly */ sources /*: ReadonlyArray<Observable<unknown>> */;
  /*:: readonly */ fixed /*: number */;
  /*:: readonly */ eager /*: boolean */;
  /*:: readonly */ id /*: number */ = nextId++;
  
  /*:: readonly */ fn /*: (last: T | void) => T */;

  constructor(sources /*: ReadonlyArray<Observable<unknown>> */, fn /*: (last: T | void) => T */, eager /*: boolean */) {
    ASSERT(currentScope !== null, "a computation is created outside a scope");
    this.sources = sources;
    this.fixed = sources.length;
    this.fn = fn;
    this.eager = eager;
    currentScope.computations.push(this);
    COUNT("computation created");
    for (let i = 0; i < sources.length; i++) {
      COUNT("observers added");
      sources[i].observers.push(this);
    }
  }

  run() /*: boolean */ {
    const value = this.fn(this.value);
    if (value === this.value) return false;
    this.value = value;
    return true;
  }
}

class Branch/*:: <F, V> */ {
  value /*: V */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  state /*: ComputationState */ = DIRTY;
  
  /*:: readonly */ sources /*: Array<Observable<unknown>> */;
  /*:: readonly */ fixed /*: number */;
  /*:: readonly */ eager /*: boolean */ = true;
  /*:: readonly */ id /*: number */ = nextId++;
  
  /*:: readonly */ select /*: () => Readonly<[number, F, ReadonlyArray<unknown>]> */;
  /*:: readonly */ make /*: (fn: F, inputs: ReadonlyArray<Tracked<unknown>>) => Tracked<V> */;
  /*:: readonly */ kind /*: typeof ARM | typeof APPLY */;
  /*:: readonly */ site /*: number */;
  /*:: readonly */ parent /*: Scope */;
  live /*: { readonly id: number, readonly inputs: ReadonlyArray<Signal<unknown>>, readonly scope: Scope, readonly output: Tracked<V> } | null */ = null;

  constructor(
    site /*: number */,
    kind /*: typeof ARM | typeof APPLY */,
    sources /*: ReadonlyArray<Tracked<unknown>> */,
    select /*: () => Readonly<[number, F, ReadonlyArray<unknown>]> */,
    make /*: (fn: F, inputs: ReadonlyArray<Tracked<unknown>>) => Tracked<V> */,
  ) {
    const parent = currentScope;
    ASSERT(parent !== null, "a computation is created outside a scope");
    this.sources = sources.slice();
    this.fixed = sources.length;
    this.select = select;
    this.make = make;
    this.kind = kind;
    this.site = site;
    this.parent = parent;
    parent.computations.push(this);
    COUNT("computation created");
    for (let i = 0; i < sources.length; i++) {
      COUNT("observers added");
      sources[i].observers.push(this);
    }
  }

  run() /*: boolean */ {
    const selected = this.select();
    const id = selected[0];
    const values = selected[2];
    let live = this.live;
    if (live !== null && id === live.id) {
      const inputs = live.inputs;
      for (let i = 0; i < inputs.length; i++) write(inputs[i], values[i]);
    } else {
      if (live !== null) {
        dispose(live.scope);
        const observers = live.output.observers;
        const index = observers.indexOf(this);
        ASSERT(index >= 0, "a branch is missing from the observers of the output it follows");
        observers[index] = observers[observers.length - 1];
        observers.pop();
      }
      const inputs /*: Array<Signal<unknown>> */ = [];
      for (let i = 0; i < values.length; i++) inputs.push(signal(values[i]));
      const site = this.site;
      const scope = createScope(
        this.parent,
        this.kind === ARM ? { kind: ARM, site, arm: id } : { kind: APPLY, site, lambda: id },
      );
      const output = withinScope(scope, () => this.make(selected[1], inputs));
      COUNT("observers added");
      this.sources[this.fixed] = output;
      output.observers.push(this);
      live = { id, inputs, scope, output };
      this.live = live;
    }
    const value = read(live.output);
    if (value === this.value) return false;
    this.value = value;
    return true;
  }
}

class Loop/*:: <T, R> */ {
  value /*: ReadonlyArray<R> */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  state /*: ComputationState */ = DIRTY;
  
  /*:: readonly */ sources /*: ReadonlyArray<Observable<unknown>> */;
  /*:: readonly */ fixed /*: number */;
  /*:: readonly */ eager /*: boolean */ = true;
  /*:: readonly */ id /*: number */ = nextId++;
  
  /*:: readonly */ array /*: Tracked<ReadonlyArray<T>> */;
  /*:: readonly */ key /*: Tracked<(item: T) => Key> | null */;
  /*:: readonly */ body /*: (item: Tracked<T>) => R */;
  /*:: readonly */ site /*: number */;
  /*:: readonly */ parent /*: Scope */;
  items /*: Map<Key, Array<{ readonly value: Signal<T>, readonly scope: Scope, readonly result: R }>> */ = new Map();

  constructor(
    site /*: number */,
    array /*: Tracked<ReadonlyArray<T>> */,
    key /*: Tracked<(item: T) => Key> | null */,
    body /*: (item: Tracked<T>) => R */,
  ) {
    const parent = currentScope;
    ASSERT(parent !== null, "a computation is created outside a scope");
    const sources = key ? [array, key] : [array];
    this.sources = sources;
    this.fixed = sources.length;
    this.array = array;
    this.key = key;
    this.body = body;
    this.site = site;
    this.parent = parent;
    parent.computations.push(this);
    COUNT("computation created");
    for (let i = 0; i < sources.length; i++) {
      COUNT("observers added");
      sources[i].observers.push(this);
    }
  }

  run() /*: boolean */ {
    const items = this.items;
    const next /*: typeof items */ = new Map();
    const results /*: Array<R> */ = [];
    const keyOf = this.key ? read(this.key) : null;
    const values = read(this.array);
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
        const scope = createScope(this.parent, {
          kind: ITERATION,
          site: this.site,
          key: id,
          occurrence: same ? same.length : 0,
        });
        item = { value: tracked, scope, result: withinScope(scope, () => this.body(tracked)) };
      }
      if (same) same.push(item);
      else next.set(id, [item]);
      results.push(item.result);
    }
    for (const rest of items.values()) {
      for (let i = 0; i < rest.length; i++) {
        COUNT("loop item_disposed");
        dispose(rest[i].scope);
      }
    }
    this.items = next;
    this.value = results;
    return true;
  }
}

function update(node /*: Observer<unknown> */) /*: void */ {
  ASSERT(node.state !== DEAD, "a disposed computation is read");
  const sources = node.sources;
  if (node.state === CHECK) {
    for (let i = 0; node.state === CHECK && i < sources.length; i++) {
      const source = sources[i];
      if (source.state !== CLEAN) update(source);
    }
  }
  if (node.state === DIRTY) {
    for (let i = 0; i < node.fixed; i++) {
      const source = sources[i];
      if (source.state !== CLEAN) update(source);
    }
    COUNT("computation run");
    if (node.run()) {
      const observers = node.observers;
      for (let i = 0; i < observers.length; i++) {
        const observer = observers[i];
        ASSERT(observer.state !== CLEAN, "a clean computation observes a changed one");
        if (observer.state !== DEAD) observer.state = DIRTY;
      }
    }
  }
  ASSERT(node.state !== DEAD, "a computation is disposed while it updates");
  node.state = CLEAN;
}

function mark(node /*: Observer<unknown> */, state /*: typeof CHECK | typeof DIRTY */) /*: void */ {
  if (node.state >= state) return;
  COUNT("computation marked");
  if (node.eager && node.state === CLEAN) {
    COUNT("computation queued");
    queue.push(node);
    sorted = false;
  }
  node.state = state;
  const observers = node.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], CHECK);
}

export function read/*:: <T> */(source /*: Tracked<T> */) /*: T */ {
  if (source.state !== CLEAN) update(source);
  return source.value;
}

export function write/*:: <T> */(source /*: Writable<T> */, value /*: T */) /*: void */ {
  if (source.value === value) return;
  source.value = value;
  const observers = source.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], DIRTY);
}

export function flush() /*: void */ {
  for (;;) {
    if (!sorted) {
      queue.sort((a, b) => b.id - a.id);
      sorted = true;
    }
    const node = queue.pop();
    if (!node) break;
    if (node.state === DEAD) {
      COUNT("computation skipped_dead");
      continue;
    }
    update(node);
  }
}

function withinScope/*:: <T> */(scope /*: Scope */, fn /*: () => T */) /*: T */ {
  const outerScope = currentScope;
  currentScope = scope;
  const result = fn();
  currentScope = outerScope;
  return result;
}

function createScope(parent /*: Scope | null */, step /*: Step | null */) /*: Scope */ {
  const scope /*: Scope */ = { parent, step, children: new Set(), computations: [], cells: [] };
  parent?.children.add(scope);
  return scope;
}

function dispose(scope /*: Scope */) /*: void */ {
  scope.parent?.children.delete(scope);
  scope.children.forEach(dispose);
  const computations = scope.computations;
  for (let i = 0; i < computations.length; i++) {
    const computation = computations[i];
    COUNT("computation disposed");
    computation.state = DEAD;
    const sources = computation.sources;
    for (let j = 0; j < sources.length; j++) {
      const source = sources[j];
      source.deadObserverCount++;
      const observers = source.observers;
      if (2 * source.deadObserverCount > observers.length) {
        COUNT("observers compacted");
        let live = 0;
        for (let k = 0; k < observers.length; k++) {
          if (observers[k].state !== DEAD) observers[live++] = observers[k];
        }
        observers.length = live;
        source.deadObserverCount = 0;
      }
    }
  }
}

export function rootScope/*:: <T> */(fn /*: () => T */) /*: { readonly value: T, dispose(): void } */ {
  const scope = createScope(null, null);
  ROOT(scope);
  return { value: withinScope(scope, fn), dispose: () => dispose(scope) };
}

export function callScope/*:: <T> */(site /*: number */, fn /*: () => T */) /*: T */ {
  ASSERT(currentScope !== null, "a scope is made outside a scope");
  return withinScope(createScope(currentScope, { kind: CALL, site }), fn);
}

export function armScope/*:: <T> */(site /*: number */, arm /*: number */, fn /*: () => T */) /*: T */ {
  ASSERT(currentScope !== null, "a scope is made outside a scope");
  return withinScope(createScope(currentScope, { kind: ARM, site, arm }), fn);
}

export function each/*:: <T, R> */(
  site /*: number */,
  array /*: ReadonlyArray<T> */,
  key /*: ((item: T) => Key) | null */,
  body /*: (item: T) => R */,
) /*: Array<R> */ {
  const parent = currentScope;
  ASSERT(parent !== null, "a scope is made outside a scope");
  const occurrences /*: Map<Key, number> */ = new Map();
  const results /*: Array<R> */ = [];
  for (let i = 0; i < array.length; i++) {
    const item = array[i];
    const id = key ? key(item) : i;
    const occurrence = occurrences.get(id) ?? 0;
    occurrences.set(id, occurrence + 1);
    const scope = createScope(parent, { kind: ITERATION, site, key: id, occurrence });
    results.push(withinScope(scope, () => body(item)));
  }
  return results;
}

function signal/*:: <T> */(value /*: T */) /*: Signal<T> */ {
  return new Signal(value);
}

export function state/*:: <T> */(site /*: number */, value /*: T */) /*: Writable<T> */ {
  const stored = signal(value);
  ASSERT(currentScope !== null, "a cell is bound outside a scope");
  currentScope.cells.push({ site, signal: stored });
  return stored;
}

export function constant/*:: <T> */(value /*: T */) /*: Tracked<T> */ {
  return signal(value);
}

export function memo/*:: <T> */(sources /*: ReadonlyArray<Tracked<unknown>> */, fn /*: () => T */) /*: Tracked<T> */ {
  return new Computation(sources, fn, false);
}

export function effect/*:: <T> */(sources /*: ReadonlyArray<Tracked<unknown>> */, fn /*: (last: T | void) => T */) /*: void */ {
  update(new Computation(sources, fn, true));
}

export function branch/*:: <F, V> */(
  site /*: number */,
  kind /*: typeof ARM | typeof APPLY */,
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Readonly<[number, F, ReadonlyArray<unknown>]> */,
  make /*: (fn: F, inputs: ReadonlyArray<Tracked<unknown>>) => Tracked<V> */,
) /*: Tracked<V> */ {
  const node = new Branch(site, kind, sources, select, make);
  update(node);
  return node;
}

export function loop/*:: <T, R> */(
  site /*: number */,
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: Tracked<(item: T) => Key> | null */,
  body /*: (item: Tracked<T>) => R */,
) /*: Tracked<ReadonlyArray<R>> */ {
  const node = new Loop(site, array, key, body);
  update(node);
  return node;
}
