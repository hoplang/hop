// @flow strict

/*::
declare class DomEventTarget {}
declare class DomEvent {
  readonly target: DomEventTarget | null;
}
declare class DomNode extends DomEventTarget {
  readonly parentNode: DomNode | null;
  readonly nextSibling: DomNode | null;
  insertBefore(node: DomNode, before: DomNode | null): DomNode;
  removeChild(child: DomNode): DomNode;
}
declare class DomText extends DomNode {
  data: string;
}
declare class DomComment extends DomNode {}
declare class DomElement extends DomNode {
  readonly localName: string;
  appendChild(node: DomNode): DomNode;
  setAttribute(name: string, value: string): void;
  toggleAttribute(name: string, force: boolean): boolean;
  addEventListener(type: string, listener: (event: DomEvent) => void): void;
  removeEventListener(type: string, listener: (event: DomEvent) => void): void;
}
declare var Node: typeof DomNode;
declare var document: {
  createTextNode(data: string): DomText,
  createComment(data: string): DomComment,
  createElement(tag: string): DomElement,
  ...
};
*/

/*::
export type Unit = Readonly<[]>;
export type Option<out T> = { readonly _tag: "Some", readonly value: T } | { readonly _tag: "None" };
type Value =
  | string
  | number
  | boolean
  | Option<Value>
  | ReadonlyArray<Value>
  | { readonly [key: string]: Value }
  | Fn<empty, Pure>
  | RenderFn<empty, Reactive>;
type StorableValue =
  | string
  | number
  | boolean
  | Option<StorableValue>
  | ReadonlyArray<StorableValue>
  | { readonly [key: string]: StorableValue };
interface Readable<out T> {
  readonly value: T;
  readonly observers: Array<Observer>;
  deadObserverCount: number;
  refresh(): void;
}
export opaque type Tracked<out T> = Readable<T>;
type ComputationState = 0 | 1 | 2 | 3;
interface Observer extends Readable<unknown> {
  state: ComputationState;
  readonly effect: boolean;
  readonly id: number;
  computing: boolean;
  readonly sources: ReadonlyArray<Readable<unknown>>;
  update(): void;
}
export type Scope = {
  readonly parent: Scope | null,
  readonly children: Set<Scope>,
  readonly nodes: Array<Observer>,
};
type Key = string | number;
type Pure = Value | Html;
type Reactive = Tracked<Value> | Html;
export opaque type Arm<out R extends Reactive> = Readonly<[number, (data: Tracked<any>) => R, ReadonlyArray<Value>]>; // flowlint-line unclear-type:off
export opaque type Fn<in P extends ReadonlyArray<Pure>, out R extends Pure> = (...args: P) => R;
export opaque type RenderFn<in P extends ReadonlyArray<Reactive>, out R extends Reactive> = Readonly<
  [number, (captures: Tracked<any>, ...args: P) => R, ReadonlyArray<Value>], // flowlint-line unclear-type:off
>;
export opaque type Attribute = (node: DomElement) => void;
export type Html = DomNode | Region | ReadonlyArray<Html>;
export type Mounted = { unmount(): void, readonly root: Scope };
export type { DomElement };
*/

function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

/* Reactivity */

const CLEAN = 0;
const CHECK = 1;
const DIRTY = 2;
const DEAD = 3;

let current /*: Observer | null */ = null;
let currentScope /*: Scope | null */ = null;
let running /*: Observer | null */ = null;
const queue /*: Array<Observer> */ = [];
let sorted = true;
let nextId = 0;

class Signal/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Array<Observer> */ = [];
  deadObserverCount /*: number */ = 0;

  constructor(value /*: T */) {
    this.value = value;
  }

  refresh() /*: void */ {}
}

class Computation/*:: <T> */ {
  /*:: readonly */ sources /*: ReadonlyArray<Readable<unknown>> */;
  /*:: readonly */ fn /*: () => T */;
  /*:: readonly */ effect /*: boolean */;
  /*:: readonly */ scope /*: Scope */;
  value /*: T */;
  state /*: ComputationState */ = DIRTY;
  /*:: readonly */ observers /*: Array<Observer> */ = [];
  deadObserverCount /*: number */ = 0;
  /*:: readonly */ id /*: number */ = nextId++;
  computing /*: boolean */ = false;

  constructor(sources /*: ReadonlyArray<Readable<unknown>> */, fn /*: () => T */, effect /*: boolean */) {
    ASSERT(!current, "a computation is created while another runs");
    ASSERT(currentScope !== null, "a computation is created outside a scope");
    this.sources = sources;
    this.fn = fn;
    this.effect = effect;
    this.scope = currentScope;
    currentScope.nodes.push(this);
    for (let i = 0; i < sources.length; i++) sources[i].observers.push(this);
  }

  refresh() /*: void */ {
    ASSERT(this.state !== DEAD, "a disposed computation is read");
    if (this.state !== CLEAN) this.update();
  }

  update() /*: void */ {
    if (this.state === CHECK) {
      const sources = this.sources;
      for (let i = 0; this.state === CHECK && i < sources.length; i++) sources[i].refresh();
    }
    if (this.state === DIRTY) {
      const outerCurrent = current;
      const outerScope = currentScope;
      current = this;
      currentScope = this.scope;
      this.computing = true;
      const value = this.fn();
      current = outerCurrent;
      currentScope = outerScope;
      this.computing = false;
      if (value !== this.value) {
        this.value = value;
        const observers = this.observers;
        for (let i = 0; i < observers.length; i++) {
          const observer = observers[i];
          ASSERT(observer.state !== CLEAN, "a clean computation observes a changed one");
          if (observer.state !== DEAD) observer.state = DIRTY;
        }
      }
    }
    ASSERT(this.state !== DEAD, "a computation is disposed while it updates");
    this.state = CLEAN;
  }
}

function signal/*:: <T> */(value /*: T */) /*: Signal<T> */ {
  return new Signal(value);
}

function read/*:: <T> */(source /*: Tracked<T> */) /*: T */ {
  ASSERT(current === null || current.sources.includes(source), "a computation reads a source it does not declare");
  source.refresh();
  return source.value;
}

function write/*:: <T> */(source /*: Signal<T> */, value /*: T */) /*: void */ {
  if (source.value === value) return;
  source.value = value;
  const observers = source.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], DIRTY);
}

function mark(node /*: Observer */, state /*: typeof CHECK | typeof DIRTY */) /*: void */ {
  ASSERT(!node.computing, "a computation is marked while it runs");
  if (node.state >= state) return;
  if (node.effect && node.state === CLEAN) {
    ASSERT(!running || node.id >= running.id, "an effect is queued before the one that runs");
    queue.push(node);
    sorted = false;
  }
  node.state = state;
  const observers = node.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], CHECK);
}

function effect/*:: <T> */(sources /*: ReadonlyArray<Readable<unknown>> */, fn /*: () => T */) /*: Computation<T> */ {
  const node = new Computation(sources, fn, true);
  node.update();
  return node;
}

function flush() /*: void */ {
  ASSERT(!current, "a flush runs while a computation runs");
  for (;;) {
    if (!sorted) {
      queue.sort((a, b) => b.id - a.id);
      sorted = true;
    }
    const node = queue.pop();
    if (!node) break;
    if (node.state === DEAD) continue;
    running = node;
    node.update();
  }
  running = null;
}

function enter() /*: Scope */ {
  const parent = currentScope;
  ASSERT(parent !== null, "a region is entered outside a scope");
  const own /*: Scope */ = { parent, children: new Set(), nodes: [] };
  parent.children.add(own);
  return own;
}

function within/*:: <T> */(own /*: Scope */, fn /*: () => T */) /*: T */ {
  const outerCurrent = current;
  const outerScope = currentScope;
  current = null;
  currentScope = own;
  const result = fn();
  current = outerCurrent;
  currentScope = outerScope;
  return result;
}

function dispose(own /*: Scope */) /*: void */ {
  own.parent?.children.delete(own);
  own.children.forEach(dispose);
  const nodes = own.nodes;
  for (let i = 0; i < nodes.length; i++) {
    const node = nodes[i];
    node.state = DEAD;
    const sources = node.sources;
    for (let j = 0; j < sources.length; j++) {
      const source = sources[j];
      source.deadObserverCount++;
      const observers = source.observers;
      if (2 * source.deadObserverCount > observers.length) {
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

/* Public API */

function memo/*:: <T> */(sources /*: ReadonlyArray<Tracked<unknown>> */, fn /*: () => T */) /*: Tracked<T> */ {
  return new Computation(sources, fn, false);
}

function constant/*:: <T> */(value /*: T */) /*: Tracked<T> */ {
  return signal(value);
}

function arm/*:: <D extends ReadonlyArray<Value>, R extends Reactive> */(index /*: number */, make /*: (data: Tracked<D>) => R */, data /*: D */) /*: Arm<R> */ {
  return [index, make, data];
}

function match(sources /*: ReadonlyArray<Tracked<unknown>> */, select /*: () => Arm<Html> */) /*: Region */ {
  const region = new Region();
  keep(sources, select, (make, data) => make(data), (html) => setRegion(region, html));
  return region;
}

function matchValue/*:: <V extends Value> */(
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Arm<Tracked<V>> */,
) /*: Tracked<V> */ {
  return keepValue(sources, select, (make, data) => make(data));
}

function render/*:: <P extends ReadonlyArray<Reactive>> */(
  closure /*: Tracked<RenderFn<P, Html>> */,
  ...args /*: P */
) /*: Region */ {
  const region = new Region();
  keep([closure], () => read(closure), (fn, captures) => fn(captures, ...args), (html) => setRegion(region, html));
  return region;
}

function renderValue/*:: <P extends ReadonlyArray<Reactive>, V extends Value> */(
  closure /*: Tracked<RenderFn<P, Tracked<V>>> */,
  ...args /*: P */
) /*: Tracked<V> */ {
  return keepValue([closure], () => read(closure), (fn, captures) => fn(captures, ...args));
}

function keepValue/*:: <K, D, V> */(
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Readonly<[number, K, D]> */,
  make /*: (key: K, data: Tracked<D>) => Tracked<V> */,
) /*: Tracked<V> */ {
  const followed /*: Array<Readable<unknown>> */ = [];
  const kept /*: Computation<Tracked<V>> */ = keep(sources, select, make, (result) => {
    if (followed.length === 0 || result === followed[1]) return;
    ASSERT(kept.observers.length === 1, "keep has an observer other than its follower");
    const follower = kept.observers[0];
    const observers = followed[1].observers;
    const index = observers.indexOf(follower);
    ASSERT(index >= 0, "a follower is missing from the observers of what it follows");
    observers[index] = observers[observers.length - 1];
    observers.pop();
    followed[1] = result;
    result.observers.push(follower);
  });
  followed.push(kept, kept.value);
  return new Computation(followed, () => read(read(kept)), false);
}

function keep/*:: <K, D, R> */(
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Readonly<[number, K, D]> */,
  make /*: (key: K, data: Tracked<D>) => R */,
  made /*: (result: R) => void */,
) /*: Computation<R> */ {
  let live /*: { readonly id: number, readonly data: Signal<D>, readonly scope: Scope, readonly result: R } | null */ = null;
  return effect(sources, () => {
    const selected = select();
    const id = selected[0];
    const value = selected[2];
    if (live && id === live.id) {
      const { data, result } = live;
      write(data, value);
      return result;
    }
    if (live) dispose(live.scope);
    const data = signal(value);
    const own = enter();
    const result = within(own, () => make(selected[1], data));
    live = { id, data, scope: own, result };
    made(result);
    return result;
  });
}

function loop/*:: <T extends Value> */(
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: Tracked<Fn<[T], Key>> | null */,
  body /*: (item: Tracked<T>) => Html */,
) /*: Region */ {
  const region = new Region();
  let items /*: Map<Key, Array<{ readonly value: Signal<T>, readonly scope: Scope, readonly result: Html }>> */ = new Map();
  effect(key ? [array, key] : [array], () => {
    const next /*: typeof items */ = new Map();
    const html /*: Array<Html> */ = [];
    const keyOf = key ? read(key) : null;
    read(array).forEach((value, index) => {
      const id = keyOf ? keyOf(value) : index;
      let item = items.get(id)?.shift();
      if (item) {
        write(item.value, value);
      } else {
        const own = signal(value);
        const scope = enter();
        item = { value: own, scope, result: within(scope, () => body(own)) };
      }
      const same = next.get(id);
      if (same) same.push(item);
      else next.set(id, [item]);
      html.push(item.result);
    });
    for (const rest of items.values()) for (let i = 0; i < rest.length; i++) dispose(rest[i].scope);
    items = next;
    setRegion(region, html);
  });
  return region;
}

function closure/*:: <C, P extends ReadonlyArray<Pure>, R extends Pure> */(
  fn /*: (captures: C, ...args: P) => R */,
  captures /*: C */,
) /*: Fn<P, R> */ {
  return (...args) => fn(captures, ...args);
}

function renderClosure/*:: <C extends ReadonlyArray<Value>, P extends ReadonlyArray<Reactive>, R extends Reactive> */(
  lambda /*: number */,
  fn /*: (captures: Tracked<C>, ...args: P) => R */,
  captures /*: C */,
) /*: RenderFn<P, R> */ {
  return [lambda, fn, captures];
}

function call/*:: <R extends Reactive> */(call /*: () => R */) /*: R */ {
  return within(enter(), call);
}

function apply/*:: <P extends ReadonlyArray<Pure>, R extends Pure> */(
  closure /*: Fn<P, R> */,
  ...args /*: P */
) /*: R */ {
  return closure(...args);
}

function cell/*:: <T extends StorableValue> */(initial /*: () => T */) /*: Tracked<Readonly<[T, Fn<[Fn<[T], T>], Unit>]>> */ {
  const value /*: Signal<T> */ = signal(initial());
  const setter /*: Fn<[Fn<[T], T>], Unit> */ = (update) => {
    write(value, apply(update, value.value));
    return [];
  };
  return memo([value], () => [read(value), setter]);
}

function attrConstant(name /*: string */, value /*: string | null */) /*: Attribute */ {
  return (node) => node.setAttribute(name, value ?? "");
}

function attrValue(name /*: string */, value /*: Tracked<string> */) /*: Attribute */ {
  return (node) => effect([value], () => node.setAttribute(name, read(value)));
}

function attrPresence(name /*: string */, present /*: Tracked<boolean> */) /*: Attribute */ {
  return (node) => effect([present], () => {
    node.toggleAttribute(name, read(present));
  });
}

const clicks /*: WeakMap<DomNode, Tracked<Fn<[], Unit>>> */ = new WeakMap();

function elem(
  tag /*: string */,
  attributes /*: ReadonlyArray<Attribute> */,
  children /*: Html | null */,
  onClick /*: Tracked<Fn<[], Unit>> | null */,
) /*: DomElement */ {
  ASSERT(!current, "an element is bound while a computation runs");
  const node = document.createElement(tag);
  for (let i = 0; i < attributes.length; i++) attributes[i](node);
  if (children) {
    const nodes = flatten(children);
    for (let i = 0; i < nodes.length; i++) node.appendChild(nodes[i]);
  }
  if (onClick) clicks.set(node, onClick);
  return node;
}

function show(html /*: Tracked<Html> */) /*: Region */ {
  const region = new Region();
  effect([html], () => setRegion(region, read(html)));
  return region;
}

function text(data /*: string */) /*: DomText */ {
  return document.createTextNode(data);
}

function dynText(data /*: Tracked<string> */) /*: DomText */ {
  const node = document.createTextNode("");
  effect([data], () => {
    node.data = read(data);
  });
  return node;
}

class Region {
  /*:: readonly */ start /*: DomComment */ = document.createComment("");
  /*:: readonly */ end /*: DomComment */ = document.createComment("");
  html /*: Html */ = [];
}

function flatten(html /*: Html */, out /*: Array<DomNode> */ = []) /*: Array<DomNode> */ {
  if (Array.isArray(html)) for (let i = 0; i < html.length; i++) flatten(html[i], out);
  else if (html instanceof Region) {
    out.push(html.start);
    flatten(html.html, out);
    out.push(html.end);
  } else out.push(html);
  return out;
}

const changed /*: Set<Region> */ = new Set();

function setRegion(region /*: Region */, html /*: Html */) /*: void */ {
  if (region.end.parentNode) changed.add(region);
  region.html = html;
}

function place() /*: void */ {
  const placing /*: Map<Region, Array<DomNode>> */ = new Map();
  const covered /*: Set<DomNode> */ = new Set();
  for (const region of changed) {
    const nodes = flatten(region.html);
    for (let i = 0; i < nodes.length; i++) covered.add(nodes[i]);
    placing.set(region, nodes);
  }
  for (const [region, nodes] of placing) {
    const parent = region.end.parentNode;
    if (parent === null || covered.has(region.start)) {
      placing.delete(region);
      continue;
    }
    const wanted = new Set(nodes);
    for (let node = region.start.nextSibling; node !== region.end; ) {
      ASSERT(node !== null, "a region's start comes after its end");
      const next = node.nextSibling;
      if (!wanted.has(node)) parent.removeChild(node);
      node = next;
    }
  }
  for (const [region, nodes] of placing) {
    const parent = region.end.parentNode;
    if (parent === null) continue;
    const index /*: Map<DomNode, number> */ = new Map();
    for (let node = region.start.nextSibling; node !== region.end; node = node.nextSibling) {
      ASSERT(node !== null, "a region's start comes after its end");
      index.set(node, index.size);
    }
    const stay = lis(nodes.map((node) => index.get(node) ?? -1));
    let ref /*: DomNode */ = region.end;
    for (let i = nodes.length - 1; i >= 0; i--) {
      const node = nodes[i];
      if (!stay[i] && node.nextSibling !== ref) parent.insertBefore(node, ref);
      ref = node;
    }
  }
  changed.clear();
}

function lis(positions /*: Array<number> */) /*: Array<boolean> */ {
  const ends /*: Array<number> */ = [];
  const previous /*: Array<number> */ = [];
  positions.forEach((position, i) => {
    if (position < 0) return;
    let low = 0;
    let high = ends.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (positions[ends[middle]] < position) low = middle + 1;
      else high = middle;
    }
    previous[i] = low > 0 ? ends[low - 1] : -1;
    ends[low] = i;
  });
  const stay = positions.map(() => false);
  for (let i = ends.length > 0 ? ends[ends.length - 1] : -1; i >= 0; i = previous[i]) stay[i] = true;
  return stay;
}

function range(from /*: number */, to /*: number */) /*: Array<number> */ {
  const out /*: Array<number> */ = [];
  for (let i = from; i <= to; i++) out.push(i);
  return out;
}

function arrayGet/*:: <T extends Value> */(array /*: ReadonlyArray<T> */, index /*: number */) /*: Option<T> */ {
  const item = array[index];
  return item === undefined ? { _tag: "None" } : { _tag: "Some", value: item };
}

function floatToInt(value /*: number */) /*: number */ {
  if (Number.isNaN(value)) return 0;
  return Math.max(-2147483648, Math.min(2147483647, Math.trunc(value)));
}

function isMultipleOf(value /*: number */, divisor /*: number */) /*: boolean */ {
  return divisor === 0 ? value === 0 : value % divisor === 0;
}

function unreachable(value /*: empty */) /*: empty */ {
  ASSERT(false, "entered unreachable code");
}

function mount(container /*: DomElement */, entry /*: () => Html */) /*: Mounted */ {
  const root /*: Scope */ = { parent: null, children: new Set(), nodes: [] };
  const result = within(root, entry);
  const region = new Region();
  region.html = result;
  const nodes = flatten(region);
  for (let i = 0; i < nodes.length; i++) container.appendChild(nodes[i]);
  const onClick = (event /*: DomEvent */) => {
    ASSERT(event.target instanceof Node, "a click has no target node");
    dispatchClick(container, event.target);
  };
  container.addEventListener("click", onClick);
  let mounted = true;
  return {
    unmount() {
      ASSERT(mounted, "an island is unmounted twice");
      mounted = false;
      dispose(root);
      container.removeEventListener("click", onClick);
      for (let node /*: DomNode | null */ = region.start; node !== null; ) {
        const next /*: DomNode | null */ = node === region.end ? null : node.nextSibling;
        container.removeChild(node);
        node = next;
      }
    },
    root,
  };
}

function dispatchClick(container /*: DomElement */, target /*: DomNode */) /*: void */ {
  const handlers /*: Array<Fn<[], Unit>> */ = [];
  for (let node /*: DomNode | null */ = target; node !== container; node = node.parentNode) {
    ASSERT(node !== null, "a click target is outside the container");
    const click = clicks.get(node);
    if (click) handlers.push(read(click));
  }
  for (const handler of handlers) apply(handler);
  flush();
  place();
}

const $ = {
  read,
  memo,
  constant,
  arm,
  match,
  matchValue,
  render,
  renderValue,
  loop,
  closure,
  renderClosure,
  call,
  apply,
  cell,
  attrConstant,
  attrValue,
  attrPresence,
  elem,
  show,
  text,
  dynText,
  range,
  arrayGet,
  floatToInt,
  isMultipleOf,
  unreachable,
  mount,
};

/*::
export type Runtime = typeof $;
*/
