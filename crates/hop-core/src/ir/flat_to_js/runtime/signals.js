// @flow strict

import { ASSERT, COUNT } from "./probes.js";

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
type Scope = {
  readonly parent: Scope | null,
  readonly children: Set<Scope>,
  readonly computations: Array<Observer<unknown>>,
};
export type Key = string | number;
export opaque type Writable<T>: Tracked<T> = Signal<T>;
*/

const CLEAN = 0;
const CHECK = 1;
const DIRTY = 2;
const DEAD = 3;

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
  /*:: readonly */ parent /*: Scope */;
  live /*: { readonly id: number, readonly inputs: ReadonlyArray<Signal<unknown>>, readonly scope: Scope, readonly output: Tracked<V> } | null */ = null;

  constructor(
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
      const scope = createScope(this.parent);
      const output = within(scope, () => this.make(selected[1], inputs));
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
  /*:: readonly */ parent /*: Scope */;
  items /*: Map<Key, Array<{ readonly value: Signal<T>, readonly scope: Scope, readonly result: R }>> */ = new Map();

  constructor(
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
      let item = items.get(id)?.shift();
      if (item) {
        COUNT("loop item_reused");
        write(item.value, value);
      } else {
        COUNT("loop item_created");
        const tracked = signal(value);
        const scope = createScope(this.parent);
        item = { value: tracked, scope, result: within(scope, () => this.body(tracked)) };
      }
      const same = next.get(id);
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

function within/*:: <T> */(scope /*: Scope */, fn /*: () => T */) /*: T */ {
  const outerScope = currentScope;
  currentScope = scope;
  const result = fn();
  currentScope = outerScope;
  return result;
}

function createScope(parent /*: Scope | null */) /*: Scope */ {
  const scope /*: Scope */ = { parent, children: new Set(), computations: [] };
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

export function createRoot/*:: <T> */(fn /*: () => T */) /*: { readonly value: T, dispose(): void } */ {
  const scope = createScope(null);
  return { value: within(scope, fn), dispose: () => dispose(scope) };
}

export function signal/*:: <T> */(value /*: T */) /*: Writable<T> */ {
  return new Signal(value);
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
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Readonly<[number, F, ReadonlyArray<unknown>]> */,
  make /*: (fn: F, inputs: ReadonlyArray<Tracked<unknown>>) => Tracked<V> */,
) /*: Tracked<V> */ {
  const node = new Branch(sources, select, make);
  update(node);
  return node;
}

export function loop/*:: <T, R> */(
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: Tracked<(item: T) => Key> | null */,
  body /*: (item: Tracked<T>) => R */,
) /*: Tracked<ReadonlyArray<R>> */ {
  const node = new Loop(array, key, body);
  update(node);
  return node;
}
