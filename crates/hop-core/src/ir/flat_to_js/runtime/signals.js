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
export opaque type Tracked<out T>: interface {} = Observable<T>;
export opaque type Writable<T>: Tracked<T> = Signal<T>;
export opaque type Computed<out T>: Tracked<T> = Observer<T>;
*/

const PHASE_IDLE = 0;
const PHASE_MUTATING = 1;
const PHASE_FLUSHING = 2;

const STATE_CLEAN = 0;
const STATE_CHECK = 1;
const STATE_DIRTY = 2;
const STATE_DEAD = 3;

let phase /*: typeof PHASE_IDLE | typeof PHASE_MUTATING | typeof PHASE_FLUSHING */ = PHASE_IDLE;
const queue /*: Array<Observer<unknown>> */ = [];
let sorted = true;
let nextId = 0;

class Signal/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  /*:: readonly */ state /*: typeof STATE_CLEAN */ = STATE_CLEAN;

  constructor(value /*: T */) {
    this.value = value;
  }
}

class Computation/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  state /*: ComputationState */ = STATE_DIRTY;

  /*:: readonly */ sources /*: ReadonlyArray<Observable<unknown>> */;
  /*:: readonly */ fixed /*: number */;
  /*:: readonly */ eager /*: boolean */;
  /*:: readonly */ id /*: number */ = nextId++;

  /*:: readonly */ fn /*: (last: T | void) => T */;

  constructor(
    sources /*: ReadonlyArray<Observable<unknown>> */,
    fn /*: (last: T | void) => T */,
    eager /*: boolean */,
  ) {
    this.sources = sources;
    this.fixed = sources.length;
    this.fn = fn;
    this.eager = eager;
    COUNT("computation created");
    for (let i = 0; i < sources.length; i++) {
      COUNT("observers added");
      sources[i].observers.push(this);
    }
  }

  run() /*: boolean */ {
    const value = this.fn(this.value);
    if (Object.is(value, this.value)) return false;
    this.value = value;
    return true;
  }
}

class Join/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer<unknown>> */ = [];
  deadObserverCount /*: number */ = 0;
  state /*: ComputationState */ = STATE_DIRTY;

  /*:: readonly */ sources /*: Array<Observable<unknown>> */;
  /*:: readonly */ fixed /*: number */ = 1;
  /*:: readonly */ eager /*: boolean */ = false;
  /*:: readonly */ id /*: number */ = nextId++;

  /*:: readonly */ outer /*: Observable<Observable<T>> */;

  constructor(outer /*: Observable<Observable<T>> */) {
    this.sources = [outer];
    this.outer = outer;
    COUNT("computation created");
    COUNT("observers added");
    outer.observers.push(this);
  }

  run() /*: boolean */ {
    const inner = read(this.outer);
    const sources = this.sources;
    const followed = sources.length > 1 ? sources[1] : null;
    if (followed !== inner) {
      if (followed !== null) {
        const observers = followed.observers;
        const index = observers.indexOf(this);
        ASSERT(index >= 0, "a join is missing from the observers of the computation it follows");
        observers[index] = observers[observers.length - 1];
        observers.pop();
      }
      COUNT("observers added");
      sources[1] = inner;
      inner.observers.push(this);
    }
    const value = read(inner);
    if (Object.is(value, this.value)) return false;
    this.value = value;
    return true;
  }
}

function update(node /*: Observer<unknown> */) /*: void */ {
  ASSERT(phase !== PHASE_MUTATING, "a computation runs while a transaction mutates");
  ASSERT(node.state !== STATE_DEAD, "a disposed computation is read");
  const sources = node.sources;
  if (node.state === STATE_CHECK) {
    for (let i = 0; node.state === STATE_CHECK && i < sources.length; i++) {
      const source = sources[i];
      if (source.state !== STATE_CLEAN) update(source);
    }
  }
  if (node.state === STATE_DIRTY) {
    for (let i = 0; i < node.fixed; i++) {
      const source = sources[i];
      if (source.state !== STATE_CLEAN) update(source);
    }
    COUNT("computation run");
    if (node.run()) {
      const observers = node.observers;
      for (let i = 0; i < observers.length; i++) {
        const observer = observers[i];
        ASSERT(observer.state !== STATE_CLEAN, "a clean computation observes a changed one");
        if (observer.state !== STATE_DEAD) observer.state = STATE_DIRTY;
      }
    }
  }
  ASSERT(node.state !== STATE_DEAD, "a computation is disposed while it updates");
  node.state = STATE_CLEAN;
}

function mark(node /*: Observer<unknown> */, state /*: typeof STATE_CHECK | typeof STATE_DIRTY */) /*: void */ {
  if (node.state >= state) return;
  COUNT("computation marked");
  if (node.eager && node.state === STATE_CLEAN) {
    COUNT("computation queued");
    queue.push(node);
    sorted = false;
  }
  node.state = state;
  const observers = node.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], STATE_CHECK);
}

export function read/*:: <T> */(source /*: Tracked<T> */) /*: T */ {
  if (source.state !== STATE_CLEAN) update(source);
  return source.value;
}

export function write/*:: <T> */(source /*: Writable<T> */, value /*: T */) /*: void */ {
  ASSERT(phase !== PHASE_IDLE, "a signal is written outside a transaction");
  if (Object.is(source.value, value)) return;
  source.value = value;
  const observers = source.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], STATE_DIRTY);
}

export function transaction(mutate /*: () => void */) /*: void */ {
  ASSERT(phase === PHASE_IDLE, "a transaction starts inside another");
  phase = PHASE_MUTATING;
  mutate();
  phase = PHASE_FLUSHING;
  for (;;) {
    if (!sorted) {
      queue.sort((a, b) => b.id - a.id);
      sorted = true;
    }
    const node = queue.pop();
    if (!node) break;
    if (node.state === STATE_DEAD) {
      COUNT("computation skipped_dead");
      continue;
    }
    update(node);
  }
  phase = PHASE_IDLE;
}

export function disposeComputation(node /*: Computed<unknown> */) /*: void */ {
  COUNT("computation disposed");
  node.state = STATE_DEAD;
  const sources = node.sources;
  for (let i = 0; i < sources.length; i++) {
    const source = sources[i];
    source.deadObserverCount++;
    const observers = source.observers;
    if (2 * source.deadObserverCount > observers.length) {
      COUNT("observers compacted");
      let live = 0;
      for (let j = 0; j < observers.length; j++) {
        if (observers[j].state !== STATE_DEAD) observers[live++] = observers[j];
      }
      observers.length = live;
      source.deadObserverCount = 0;
    }
  }
}

export function signal/*:: <T> */(value /*: T */) /*: Writable<T> */ {
  return new Signal(value);
}

export function constant/*:: <T> */(value /*: T */) /*: Tracked<T> */ {
  return new Signal(value);
}

export function lazyComputation/*:: <T> */(sources /*: ReadonlyArray<Tracked<unknown>> */, fn /*: () => T */) /*: Computed<T> */ {
  return new Computation(sources, fn, false);
}

export function eagerComputation/*:: <T> */(
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  fn /*: (last: T | void) => T */,
) /*: Computed<T> */ {
  const node = new Computation(sources, fn, true);
  update(node);
  return node;
}

export function joinComputation/*:: <T> */(outer /*: Tracked<Tracked<T>> */) /*: Computed<T> */ {
  return new Join(outer);
}
