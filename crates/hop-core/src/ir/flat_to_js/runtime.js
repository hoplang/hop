// @flow strict

/*::
declare class DomEventTarget {}
declare class DomEvent {
  readonly target: DomEventTarget | null;
}
declare class DomNode extends DomEventTarget {
  readonly parentNode: DomNode | null;
  readonly nextSibling: DomNode | null;
  readonly firstChild: DomNode | null;
  cloneNode(deep: boolean): DomNode;
  insertBefore(node: DomNode, before: DomNode | null): DomNode;
  removeChild(child: DomNode): DomNode;
  [key: symbol]: Tracked<Fn<[], Unit>> | Fn<[], Unit> | void;
}
declare class DomText extends DomNode {
  data: string;
}
declare class DomComment extends DomNode {}
declare class DomElement extends DomNode {
  readonly localName: string;
  textContent: string;
  appendChild(node: DomNode): DomNode;
  setAttribute(name: string, value: string): void;
  toggleAttribute(name: string, force: boolean): boolean;
  addEventListener(type: string, listener: (event: DomEvent) => void): void;
  removeEventListener(type: string, listener: (event: DomEvent) => void): void;
}
declare var Node: typeof DomNode;
declare var Element: Class<DomElement>;
declare var Text: Class<DomText>;
declare var Comment: Class<DomComment>;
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
  | Fn<empty, PureValue>
  | RenderFn<empty, ReactiveValue>;
type StorableValue =
  | string
  | number
  | boolean
  | Option<StorableValue>
  | ReadonlyArray<StorableValue>
  | { readonly [key: string]: StorableValue };
interface Observable<out T> {
  readonly value: T;
  readonly observers: Array<Observer>;
  deadObserverCount: number;
  refresh(): void;
}
export opaque type Tracked<out T> = Observable<T>;
type ComputationState = 0 | 1 | 2 | 3;
type Markers = { readonly kind: 0, readonly start: DomComment, readonly end: DomComment };
type Owner = { readonly kind: 1, readonly element: DomElement };
type Anchor = Markers | Owner;
interface Observer extends Observable<unknown> {
  state: ComputationState;
  readonly effect: boolean;
  readonly id: number;
  readonly sources: ReadonlyArray<Observable<unknown>>;
  update(): void;
}
export type Scope = {
  readonly parent: Scope | null,
  readonly children: Set<Scope>,
  readonly nodes: Array<Observer>,
};
type Key = string | number;
type PureValue = Value | Html;
type ReactiveValue = Tracked<Value> | Html;
export opaque type Arm<out R extends ReactiveValue> = Readonly<[number, (data: Tracked<any>) => R, ReadonlyArray<Value>]>; // flowlint-line unclear-type:off
export type Fn<in P extends ReadonlyArray<PureValue>, out R extends PureValue> = (...args: P) => R;
export opaque type RenderFn<in P extends ReadonlyArray<ReactiveValue>, out R extends ReactiveValue> = Readonly<
  [number, (captures: Tracked<any>, ...args: P) => R, ReadonlyArray<Value>], // flowlint-line unclear-type:off
>;
export type Html = DomNode | Region | ReadonlyArray<Html>;
export type Mounted = { unmount(): void, readonly root: Scope };
export type { DomComment, DomElement, DomText };
type ElementShape = Readonly<[string, ReadonlyArray<string>, ReadonlyArray<Shape>]>;
type Shape = ElementShape | string | null;
*/

function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

/*:: declare var countHook: void | ((name: string) => void); */
const COUNT /*: (name: string) => void */ = typeof countHook === "function" ? countHook : () => {};

/* Reactivity */

const CLEAN = 0;
const CHECK = 1;
const DIRTY = 2;
const DEAD = 3;

const MARKERS = 0;
const OWNER = 1;

let currentScope /*: Scope | null */ = null;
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
  /*:: readonly */ sources /*: ReadonlyArray<Observable<unknown>> */;
  /*:: readonly */ fn /*: () => T */;
  /*:: readonly */ effect /*: boolean */;
  value /*: T */;
  state /*: ComputationState */ = DIRTY;
  /*:: readonly */ observers /*: Array<Observer> */ = [];
  deadObserverCount /*: number */ = 0;
  /*:: readonly */ id /*: number */ = nextId++;

  constructor(sources /*: ReadonlyArray<Observable<unknown>> */, fn /*: () => T */, effect /*: boolean */) {
    ASSERT(currentScope !== null, "a computation is created outside a scope");
    this.sources = sources;
    this.fn = fn;
    this.effect = effect;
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
      if (this.state === CHECK) {
        COUNT("computation checked clean");
      }
    }
    if (this.state === DIRTY) {
      const sources = this.sources;
      for (let i = 0; i < sources.length; i++) sources[i].refresh();
      COUNT("computation run");
      const value = this.fn();
      if (value !== this.value) {
        this.value = value;
        const observers = this.observers;
        for (let i = 0; i < observers.length; i++) {
          const observer = observers[i];
          ASSERT(observer.state !== CLEAN, "a clean computation observes a changed one");
          if (observer.state !== DEAD) observer.state = DIRTY;
        }
      } else if (!this.effect) {
        COUNT("computation run unchanged");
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
  if (node.state >= state) return;
  COUNT("computation marked");
  if (node.effect && node.state === CLEAN) {
    COUNT("effect queued");
    queue.push(node);
    sorted = false;
  }
  node.state = state;
  const observers = node.observers;
  for (let i = 0; i < observers.length; i++) mark(observers[i], CHECK);
}

function effect/*:: <T> */(sources /*: ReadonlyArray<Observable<unknown>> */, fn /*: () => T */) /*: Computation<T> */ {
  const node = new Computation(sources, fn, true);
  node.update();
  return node;
}

function flush() /*: void */ {
  for (;;) {
    if (!sorted) {
      queue.sort((a, b) => b.id - a.id);
      sorted = true;
    }
    const node = queue.pop();
    if (!node) break;
    if (node.state === DEAD) {
      COUNT("effect skipped dead");
      continue;
    }
    node.update();
  }
}

function enter(parent /*: Scope | null */) /*: Scope */ {
  ASSERT(parent !== null, "a region is entered outside a scope");
  const own /*: Scope */ = { parent, children: new Set(), nodes: [] };
  parent.children.add(own);
  return own;
}

function within/*:: <T> */(own /*: Scope */, fn /*: () => T */) /*: T */ {
  const outerScope = currentScope;
  currentScope = own;
  const result = fn();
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

function arm/*:: <D extends ReadonlyArray<Value>, R extends ReactiveValue> */(index /*: number */, make /*: (data: Tracked<D>) => R */, data /*: D */) /*: Arm<R> */ {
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

function render/*:: <P extends ReadonlyArray<ReactiveValue>> */(
  closure /*: Tracked<RenderFn<P, Html>> */,
  ...args /*: P */
) /*: Region */ {
  const region = new Region();
  keep([closure], () => read(closure), (fn, captures) => fn(captures, ...args), (html) => setRegion(region, html));
  return region;
}

function renderValue/*:: <P extends ReadonlyArray<ReactiveValue>, V extends Value> */(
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
  const followed /*: Array<Observable<unknown>> */ = [];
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
  const parent = currentScope;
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
    const own = enter(parent);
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
  const parent = currentScope;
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
        const scope = enter(parent);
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

function renderClosure/*:: <C extends ReadonlyArray<Value>, P extends ReadonlyArray<ReactiveValue>, R extends ReactiveValue> */(
  lambda /*: number */,
  fn /*: (captures: Tracked<C>, ...args: P) => R */,
  captures /*: C */,
) /*: RenderFn<P, R> */ {
  return [lambda, fn, captures];
}

function call/*:: <R extends ReactiveValue> */(call /*: () => R */) /*: R */ {
  return within(enter(currentScope), call);
}

function cell/*:: <T extends StorableValue> */(initial /*: () => T */) /*: Tracked<Readonly<[T, Fn<[Fn<[T], T>], Unit>]>> */ {
  const value /*: Signal<T> */ = signal(initial());
  const setter /*: Fn<[Fn<[T], T>], Unit> */ = (update) => {
    write(value, update(value.value));
    return [];
  };
  return memo([value], () => [read(value), setter]);
}

function attrValue(node /*: DomElement */, name /*: string */, value /*: Tracked<string> */) /*: void */ {
  effect([value], () => node.setAttribute(name, read(value)));
}

function attrPresence(node /*: DomElement */, name /*: string */, present /*: Tracked<boolean> */) /*: void */ {
  effect([present], () => {
    node.toggleAttribute(name, read(present));
  });
}

const clickHandler /*: symbol */ = Symbol();

function template(shape /*: ElementShape */) /*: () => DomElement */ {
  let made /*: DomElement | null */ = null;
  return () => {
    if (made === null) made = buildElement(shape);
    const clone = made.cloneNode(true);
    ASSERT(clone instanceof Element, "a template clones to an element");
    return clone;
  };
}

function buildElement(shape /*: ElementShape */) /*: DomElement */ {
  const node = document.createElement(shape[0]);
  const attributes = shape[1];
  for (let i = 0; i < attributes.length; i += 2) node.setAttribute(attributes[i], attributes[i + 1]);
  const children = shape[2];
  for (let i = 0; i < children.length; i++) {
    const child = children[i];
    if (child === null) node.appendChild(document.createComment(""));
    else if (typeof child === "string") node.appendChild(document.createTextNode(child));
    else node.appendChild(buildElement(child));
  }
  return node;
}

function child/*:: <T> */(node /*: DomNode */, kind /*: Class<T> */) /*: T */ {
  const found = node.firstChild;
  ASSERT(found instanceof kind, "a clone has the shape of its template");
  return found;
}

function next/*:: <T> */(node /*: DomNode */, kind /*: Class<T> */) /*: T */ {
  const found = node.nextSibling;
  ASSERT(found instanceof kind, "a clone has the shape of its template");
  return found;
}

function click(node /*: DomElement */, onClick /*: Tracked<Fn<[], Unit>> | Fn<[], Unit> */) /*: void */ {
  node[clickHandler] = onClick;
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
  bindText(node, data);
  return node;
}

function content(node /*: DomElement */, data /*: Tracked<string> */) /*: void */ {
  let text /*: DomText | null */ = null;
  effect([data], () => {
    const value = read(data);
    if (text !== null) {
      text.data = value;
      return;
    }
    node.textContent = value;
    const child = node.firstChild;
    ASSERT(child === null || child instanceof Text, "the content of an element is a text");
    text = child;
  });
}

function bindText(node /*: DomText */, data /*: Tracked<string> */) /*: void */ {
  effect([data], () => {
    node.data = read(data);
  });
}

class Region {
  anchor /*: Anchor | null */ = null;
  html /*: Html */ = [];
}

function markersOf(region /*: Region */) /*: Markers */ {
  const anchor = region.anchor;
  if (anchor !== null && anchor.kind === MARKERS) return anchor;
  const markers /*: Markers */ = { kind: MARKERS, start: document.createComment(""), end: document.createComment("") };
  region.anchor = markers;
  return markers;
}

function put(parent /*: DomNode */, html /*: Html */, before /*: DomNode | null */) /*: void */ {
  if (Array.isArray(html)) for (let i = 0; i < html.length; i++) put(parent, html[i], before);
  else if (html instanceof Region) {
    const { start, end } = markersOf(html);
    parent.insertBefore(start, before);
    put(parent, html.html, before);
    parent.insertBefore(end, before);
  } else parent.insertBefore(html, before);
}

function fill(parent /*: DomElement */, html /*: Html */) /*: void */ {
  if (html instanceof Region) {
    html.anchor = { kind: OWNER, element: parent };
    put(parent, html.html, null);
  } else put(parent, html, null);
}

function insert(parent /*: DomElement */, start /*: DomComment */, end /*: DomComment */, html /*: Html */) /*: void */ {
  if (html instanceof Region) {
    html.anchor = { kind: MARKERS, start, end };
    put(parent, html.html, end);
  } else put(parent, html, end);
}

function flatten(html /*: Html */, out /*: Array<DomNode> */ = []) /*: Array<DomNode> */ {
  if (Array.isArray(html)) for (let i = 0; i < html.length; i++) flatten(html[i], out);
  else if (html instanceof Region) {
    const { start, end } = markersOf(html);
    out.push(start);
    flatten(html.html, out);
    out.push(end);
  } else out.push(html);
  return out;
}

function setRegion(region /*: Region */, html /*: Html */) /*: void */ {
  region.html = html;
  const anchor = region.anchor;
  if (anchor === null) return;
  const owner = anchor.kind === OWNER ? anchor.element : null;
  const start = anchor.kind === MARKERS ? anchor.start : null;
  const end = anchor.kind === MARKERS ? anchor.end : null;
  const parent = owner ?? end?.parentNode ?? null;
  if (parent === null) return;
  const nodes = flatten(html);
  let first = start !== null ? start.nextSibling : parent.firstChild;
  const wanted = new Set(nodes);
  let keeps = owner === null;
  if (owner !== null && nodes.length > 0) {
    for (let node = first; node !== null && !keeps; node = node.nextSibling) keeps = wanted.has(node);
  }
  if (!keeps) {
    if (owner !== null && first !== null) owner.textContent = "";
    first = null;
  }
  for (let node = first; node !== end; ) {
    ASSERT(node !== null, "a region's start comes after its end");
    const next = node.nextSibling;
    if (!wanted.has(node)) parent.removeChild(node);
    node = next;
  }
  first = start !== null ? start.nextSibling : parent.firstChild;
  if (first === end) {
    for (let i = 0; i < nodes.length; i++) parent.insertBefore(nodes[i], end);
    return;
  }
  const index /*: Map<DomNode, number> */ = new Map();
  for (let node = first; node !== end; node = node.nextSibling) {
    ASSERT(node !== null, "a region's start comes after its end");
    index.set(node, index.size);
  }
  const positions = nodes.map((node) => index.get(node) ?? -1);
  const stay = lis(positions);
  let ref /*: DomNode | null */ = end;
  for (let i = nodes.length - 1; i >= 0; i--) {
    const node = nodes[i];
    if (!stay[i] && (positions[i] < 0 || node.nextSibling !== ref)) parent.insertBefore(node, ref);
    ref = node;
  }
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
  put(container, region, null);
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
      const { start, end } = markersOf(region);
      for (let node /*: DomNode | null */ = start; node !== null; ) {
        const next /*: DomNode | null */ = node === end ? null : node.nextSibling;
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
    const click = node[clickHandler];
    if (typeof click === "function") handlers.push(click);
    else if (click) handlers.push(read(click));
  }
  for (const handler of handlers) handler();
  flush();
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
  renderClosure,
  call,
  cell,
  attrValue,
  attrPresence,
  template,
  child,
  next,
  Element,
  Text,
  Comment,
  click,
  bindText,
  content,
  fill,
  insert,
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
