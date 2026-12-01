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
  append(...nodes: Array<DomNode | string>): void;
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
export opaque type Memo<out T>: () => T = () => T;
export opaque type Source<out T>: () => T = () => T;
export type Tracked<out T> = Memo<T> | Source<T>;
type State = 0 | 1 | 2;
interface Readable {
  readonly observers: Set<Observer>;
  refresh(): void;
}
interface Observer {
  state: State;
  readonly effect: boolean;
  readonly id: number;
  disposed: boolean;
  computing: boolean;
  readonly sources: Set<Readable>;
  readonly observers: Set<Observer>;
  refresh(): void;
  update(): void;
}
export type Scope = {
  readonly parent: Scope | null,
  readonly step: string,
  readonly children: Map<string, Scope>,
  readonly cells: Map<number, Stored>,
  readonly elements: Map<number, DomElement>,
  readonly nodes: Array<Observer>,
};
interface Stored {
  readonly value: StorableValue;
}
type Key = string | number;
type Pure = Value | Html;
type Reactive = Tracked<Value> | Html;
export opaque type Arm<out R extends Reactive> = Readonly<[number, (data: Source<any>) => R, ReadonlyArray<Value>]>; // flowlint-line unclear-type:off
export opaque type Fn<in P extends ReadonlyArray<Pure>, out R extends Pure> = (...args: P) => R;
export opaque type RenderFn<in P extends ReadonlyArray<Reactive>, out R extends Reactive> = Readonly<
  [number, (captures: Source<any>, ...args: P) => R, ReadonlyArray<Value>], // flowlint-line unclear-type:off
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

let listener /*: Observer | null */ = null;
let currentScope /*: Scope | null */ = null;
let running /*: Observer | null */ = null;
const queue /*: Array<Observer> */ = [];
let sorted = true;
let nextId = 0;

class Signal/*:: <T> */ {
  value /*: T */;
  /*:: readonly */ observers /*: Set<Observer> */ = new Set();

  constructor(value /*: T */) {
    this.value = value;
  }

  refresh() /*: void */ {}
}

class Computation/*:: <T> */ {
  /*:: readonly */ fn /*: () => T */;
  /*:: readonly */ effect /*: boolean */;
  /*:: readonly */ scope /*: Scope */;
  value /*: T */;
  state /*: State */ = DIRTY;
  /*:: readonly */ sources /*: Set<Readable> */ = new Set();
  /*:: readonly */ observers /*: Set<Observer> */ = new Set();
  /*:: readonly */ id /*: number */ = nextId++;
  disposed /*: boolean */ = false;
  computing /*: boolean */ = false;

  constructor(fn /*: () => T */, effect /*: boolean */) {
    ASSERT(!listener, "a computation is created while another runs");
    ASSERT(currentScope !== null, "a computation is created outside a scope");
    this.fn = fn;
    this.effect = effect;
    this.scope = currentScope;
    currentScope.nodes.push(this);
  }

  refresh() /*: void */ {
    ASSERT(!this.disposed, "a disposed computation is read");
    if (this.state !== CLEAN) this.update();
  }

  update() /*: void */ {
    if (this.state === CHECK) {
      for (const source of this.sources) {
        source.refresh();
        if (this.state === DIRTY) break;
      }
    }
    if (this.state === DIRTY) {
      for (const source of this.sources) source.observers.delete(this);
      this.sources.clear();
      const outerListener = listener;
      const outerScope = currentScope;
      listener = this;
      currentScope = this.scope;
      this.computing = true;
      const value = this.fn();
      listener = outerListener;
      currentScope = outerScope;
      this.computing = false;
      if (value !== this.value) {
        this.value = value;
        for (const observer of this.observers) {
          ASSERT(observer.state !== CLEAN, "a clean computation observes a changed one");
          observer.state = DIRTY;
        }
      }
    }
    this.state = CLEAN;
  }
}

function signal/*:: <T> */(value /*: T */) /*: Signal<T> */ {
  return new Signal(value);
}

function read/*:: <T> */(source /*: Signal<T> | Computation<T> */) /*: T */ {
  source.refresh();
  const reader = listener;
  if (reader) {
    reader.sources.add(source);
    source.observers.add(reader);
  }
  return source.value;
}

function write/*:: <T> */(source /*: Signal<T> */, value /*: T */) /*: void */ {
  if (source.value === value) return;
  source.value = value;
  for (const observer of source.observers) mark(observer, DIRTY);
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
  for (const observer of node.observers) mark(observer, CHECK);
}

function effect/*:: <T> */(fn /*: () => T */) /*: Computation<T> */ {
  const node = new Computation(fn, true);
  node.update();
  return node;
}

function flush() /*: void */ {
  ASSERT(!listener, "a flush runs while a computation runs");
  for (;;) {
    if (!sorted) {
      queue.sort((a, b) => b.id - a.id);
      sorted = true;
    }
    const node = queue.pop();
    if (!node) break;
    if (node.disposed) continue;
    running = node;
    node.update();
  }
  running = null;
}

function enter(step /*: string */) /*: Scope */ {
  const parent = currentScope;
  ASSERT(parent !== null, "a region is entered outside a scope");
  ASSERT(!parent.children.has(step), "two regions at the same step");
  const own /*: Scope */ = {
    parent,
    step,
    children: new Map(),
    cells: new Map(),
    elements: new Map(),
    nodes: [],
  };
  parent.children.set(step, own);
  return own;
}

function within/*:: <T> */(own /*: Scope */, fn /*: () => T */) /*: T */ {
  const outerListener = listener;
  const outerScope = currentScope;
  listener = null;
  currentScope = own;
  const result = fn();
  listener = outerListener;
  currentScope = outerScope;
  return result;
}

function dispose(own /*: Scope */) /*: void */ {
  own.parent?.children.delete(own.step);
  for (const child of own.children.values()) dispose(child);
  for (const node of own.nodes) {
    node.disposed = true;
    for (const source of node.sources) source.observers.delete(node);
    for (const observer of node.observers) observer.sources.delete(node);
  }
}

/* Public API */

function memo/*:: <T> */(fn /*: () => T */) /*: Memo<T> */ {
  const node = new Computation(fn, false);
  return () => read(node);
}

function arm/*:: <D extends ReadonlyArray<Value>, R extends Reactive> */(index /*: number */, make /*: (data: Source<D>) => R */, data /*: D */) /*: Arm<R> */ {
  return [index, make, data];
}

function match(site /*: number */, select /*: () => Arm<Html> */) /*: Region */ {
  const region = new Region();
  keep(site, select, (make, data) => make(data), (html) => setRegion(region, html));
  return region;
}

function matchValue/*:: <V extends Value> */(site /*: number */, select /*: () => Arm<Tracked<V>> */) /*: Memo<V> */ {
  const kept = keep(site, select, (make, data) => make(data), () => {});
  return memo(() => read(kept)());
}

function render/*:: <P extends ReadonlyArray<Reactive>> */(
  site /*: number */,
  closure /*: Tracked<RenderFn<P, Html>> */,
  ...args /*: P */
) /*: Region */ {
  const region = new Region();
  keep(site, closure, (fn, captures) => fn(captures, ...args), (html) => setRegion(region, html));
  return region;
}

function renderValue/*:: <P extends ReadonlyArray<Reactive>, V extends Value> */(
  site /*: number */,
  closure /*: Tracked<RenderFn<P, Tracked<V>>> */,
  ...args /*: P */
) /*: Memo<V> */ {
  const kept = keep(site, closure, (fn, captures) => fn(captures, ...args), () => {});
  return memo(() => read(kept)());
}

function keep/*:: <K, D, R> */(
  site /*: number */,
  select /*: () => Readonly<[number, K, D]> */,
  make /*: (key: K, data: Source<D>) => R */,
  made /*: (result: R) => void */,
) /*: Computation<R> */ {
  let live /*: { readonly id: number, readonly data: Signal<D>, readonly scope: Scope, readonly result: R } | null */ = null;
  return effect(() => {
    const [id, key, value] = select();
    if (live && id === live.id) {
      const { data, result } = live;
      write(data, value);
      return result;
    }
    if (live) dispose(live.scope);
    const data = signal(value);
    const own = enter(`${site}:${id}`);
    const result = within(own, () => make(key, () => read(data)));
    live = { id, data, scope: own, result };
    made(result);
    return result;
  });
}

function loop/*:: <T extends Value> */(
  site /*: number */,
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: ((item: Source<T>) => Key) | null */,
  body /*: (item: Source<T>) => Html */,
) /*: Region */ {
  const region = new Region();
  let items /*: Map<Key, Array<{ readonly value: Signal<T>, readonly scope: Scope, readonly result: Html }>> */ = new Map();
  effect(() => {
    const next /*: typeof items */ = new Map();
    const html /*: Array<Html> */ = [];
    array().forEach((value, index) => {
      const id = key ? key(() => value) : index;
      const occurrence = next.get(id)?.length ?? 0;
      let item = items.get(id)?.shift();
      if (item) {
        write(item.value, value);
      } else {
        const own = signal(value);
        const scope = enter(`${site}:${JSON.stringify([id, occurrence])}`);
        item = { value: own, scope, result: within(scope, () => body(() => read(own))) };
      }
      const same = next.get(id);
      if (same) same.push(item);
      else next.set(id, [item]);
      html.push(item.result);
    });
    for (const rest of items.values()) for (const item of rest) dispose(item.scope);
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
  fn /*: (captures: Source<C>, ...args: P) => R */,
  captures /*: C */,
) /*: RenderFn<P, R> */ {
  return [lambda, fn, captures];
}

function call/*:: <R extends Reactive> */(site /*: number */, call /*: () => R */) /*: R */ {
  return within(enter(String(site)), call);
}

function apply/*:: <P extends ReadonlyArray<Pure>, R extends Pure> */(
  closure /*: Fn<P, R> */,
  ...args /*: P */
) /*: R */ {
  return closure(...args);
}

function cell/*:: <T extends StorableValue> */(site /*: number */, initial /*: () => T */) /*: Memo<Readonly<[T, Fn<[Fn<[T], T>], Unit>]>> */ {
  const own = currentScope;
  ASSERT(own !== null, "a cell is bound outside a scope");
  ASSERT(!own.cells.has(site), "two cells of the same binding");
  const value /*: Signal<T> */ = signal(initial());
  own.cells.set(site, value);
  const setter /*: Fn<[Fn<[T], T>], Unit> */ = (update) => {
    write(value, apply(update, value.value));
    return [];
  };
  return memo(() => [read(value), setter]);
}

function attrConstant(name /*: string */, value /*: string | null */) /*: Attribute */ {
  return (node) => node.setAttribute(name, value ?? "");
}

function attrValue(name /*: string */, value /*: Tracked<string> */) /*: Attribute */ {
  return (node) => effect(() => node.setAttribute(name, value()));
}

function attrPresence(name /*: string */, present /*: Tracked<boolean> */) /*: Attribute */ {
  return (node) => effect(() => {
    node.toggleAttribute(name, present());
  });
}

const clicks /*: WeakMap<DomNode, Tracked<Fn<[], Unit>>> */ = new WeakMap();

function elem(
  site /*: number */,
  tag /*: string */,
  attributes /*: ReadonlyArray<Attribute> */,
  children /*: Html | null */,
  onClick /*: Tracked<Fn<[], Unit>> | null */,
) /*: DomElement */ {
  const own = currentScope;
  ASSERT(own !== null, "an element is bound outside a scope");
  ASSERT(!listener, "an element is bound while a computation runs");
  ASSERT(!own.elements.has(site), "two elements of the same binding");
  const node = document.createElement(tag);
  own.elements.set(site, node);
  for (const attribute of attributes) attribute(node);
  if (children) node.append(...flatten(children));
  if (onClick) clicks.set(node, onClick);
  return node;
}

function show(html /*: Tracked<Html> */) /*: Region */ {
  const region = new Region();
  effect(() => setRegion(region, html()));
  return region;
}

function text(data /*: string */) /*: DomText */ {
  return document.createTextNode(data);
}

function dynText(data /*: Tracked<string> */) /*: DomText */ {
  const node = document.createTextNode("");
  effect(() => {
    node.data = data();
  });
  return node;
}

class Region {
  /*:: readonly */ start /*: DomComment */ = document.createComment("");
  /*:: readonly */ end /*: DomComment */ = document.createComment("");
  html /*: Html */ = [];
}

function flatten(html /*: Html */, out /*: Array<DomNode> */ = []) /*: Array<DomNode> */ {
  if (Array.isArray(html)) for (const part of html) flatten(part, out);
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
    for (const node of nodes) covered.add(node);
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
  const root /*: Scope */ = {
    parent: null,
    step: "",
    children: new Map(),
    cells: new Map(),
    elements: new Map(),
    nodes: [],
  };
  const result = within(root, entry);
  const region = new Region();
  region.html = result;
  container.append(...flatten(region));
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
    if (click) handlers.push(click());
  }
  for (const handler of handlers) apply(handler);
  flush();
  place();
}

const $ = {
  memo,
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
