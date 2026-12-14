// @flow strict

import { read, write, transaction } from "./signals.js";
import { createRootScope, state, memo, effect, onDispose, join, branch, loop, ARM, APPLY } from "./scopes.js";
import { ASSERT, REGISTER_INTERVAL } from "./probes.js";
export { read, constant } from "./signals.js";
export { memo, effect, createCallScope, createArmScope, each } from "./scopes.js";

/*::
import type { Tracked, Writable } from "./signals.js";
import type { Key, Scope } from "./scopes.js";
import type { HotReload } from "./hot_reload.js";
export type { Tracked } from "./signals.js";
export type { Scope } from "./scopes.js";
*/

/*::
declare class DomEventTarget {}
declare class DomEvent {
  readonly target: DomEventTarget | null;
  readonly shiftKey: boolean;
  readonly ctrlKey: boolean;
  readonly altKey: boolean;
  readonly metaKey: boolean;
  preventDefault(): void;
  stopPropagation(): void;
}
declare class DomNode extends DomEventTarget {
  readonly parentNode: DomNode | null;
  readonly nextSibling: DomNode | null;
  readonly firstChild: DomNode | null;
  cloneNode(deep: boolean): DomNode;
  insertBefore(node: DomNode, before: DomNode | null): DomNode;
  removeChild(child: DomNode): DomNode;
  [key: symbol]: Tracked<Fn<[ClickEvent], Unit>> | Fn<[ClickEvent], Unit> | void;
}
declare class DomText extends DomNode {
  data: string;
}
declare class DomComment extends DomNode {}
declare class DomElement extends DomNode {
  readonly localName: string;
  textContent: string;
  value: string;
  checked: boolean;
  appendChild(node: DomNode): DomNode;
  setAttribute(name: string, value: string): void;
  toggleAttribute(name: string, force: boolean): boolean;
  addEventListener(type: string, listener: (event: DomEvent) => void): void;
}
declare var Node: typeof DomNode;
declare var Element: typeof DomElement;
declare var Text: typeof DomText;
declare var Comment: typeof DomComment;
declare opaque type IntervalId;
declare function setInterval(callback: () => void, ms: number): IntervalId;
declare function clearInterval(id: IntervalId): void;

declare var document: {
  readonly head: DomElement,
  createTextNode(data: string): DomText,
  createComment(data: string): DomComment,
  createElement(tag: string): DomElement,
  createElementNS(namespace: string, tag: string): DomElement,
  ...
};
*/

/*::
type Unit = Readonly<[]>;
type ClickEvent = {
  readonly shift: boolean,
  readonly ctrl: boolean,
  readonly alt: boolean,
  readonly meta: boolean,
  readonly prevent_default: Fn<[], Unit>,
  readonly stop_propagation: Fn<[], Unit>,
};
type InputEvent = { readonly value: string, readonly checked: boolean };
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
  | ReadonlyArray<StorableValue>
  | { readonly [key: string]: StorableValue };
type Markers = { readonly kind: 0, readonly start: DomComment, readonly end: DomComment };
type Owner = { readonly kind: 1, readonly element: DomElement };
type Anchor = Markers | Owner;
type PureValue = Value | Html;
type ReactiveValue = Tracked<Value> | Html;
type Inputs<D extends ReadonlyArray<Value>> = { readonly [K in keyof D]: Tracked<D[K]> };
opaque type Arm<out R extends ReactiveValue> = Readonly<[number, (scope: Scope, inputs: any) => R, ReadonlyArray<Value>]>; // flowlint-line unclear-type:off
export type Fn<in P extends ReadonlyArray<PureValue>, out R extends PureValue> = (...args: P) => R;
export opaque type RenderFn<in P extends ReadonlyArray<ReactiveValue>, out R extends ReactiveValue> = Readonly<
  [number, (scope: Scope, captures: any, ...args: P) => R, ReadonlyArray<Value>], // flowlint-line unclear-type:off
>;
export type Html = DomNode | Region | ReadonlyArray<Html>;
export opaque type Program = (scope: Scope) => Html;
export type Root = { load(program: Program): void };
export type { DomComment, DomElement, DomText };
type ElementShape =
  | Readonly<[string, ReadonlyArray<string>, ReadonlyArray<Shape>]>
  | Readonly<[string, ReadonlyArray<string>, ReadonlyArray<Shape>, true]>;
type Shape = ElementShape | string | null;
*/

const MARKERS = 0;
const OWNER = 1;

const clickHandler /*: symbol */ = Symbol();

const inputHandlers /*: WeakMap<DomElement, Tracked<Fn<[InputEvent], Unit>> | Fn<[InputEvent], Unit>> */ =
  new WeakMap();

let hotReload /*: HotReload | null */ = null;

export function installHotReload(hooks /*: HotReload | null */) /*: void */ {
  hotReload = hooks;
}

class Region {
  anchor /*: Anchor | null */ = null;
  html /*: Html */ = [];
}

export function arm/*:: <const D extends ReadonlyArray<Value>, R extends ReactiveValue> */(
  index /*: number */,
  fn /*: (scope: Scope, inputs: Inputs<D>) => R */,
  data /*: D */,
) /*: Arm<R> */ {
  return [index, fn, data];
}

export function match/*:: <V extends Value> */(
  scope /*: Scope */,
  site /*: number */,
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Arm<Tracked<V>> */,
) /*: Tracked<V> */ {
  return join(
    scope,
    branch(scope, site, ARM, sources, select, (scope, fn, inputs) => fn(scope, inputs)),
  );
}

export function matchHtml(
  scope /*: Scope */,
  site /*: number */,
  sources /*: ReadonlyArray<Tracked<unknown>> */,
  select /*: () => Arm<Html> */,
) /*: Region */ {
  return show(
    scope,
    branch(scope, site, ARM, sources, select, (scope, fn, inputs) => fn(scope, inputs)),
  );
}

export function renderFn/*:: <const C extends ReadonlyArray<Value>, P extends ReadonlyArray<ReactiveValue>, R extends ReactiveValue> */(
  lambda /*: number */,
  fn /*: (scope: Scope, captures: Inputs<C>, ...args: P) => R */,
  captures /*: C */,
) /*: RenderFn<P, R> */ {
  return [lambda, fn, captures];
}

export function apply/*:: <P extends ReadonlyArray<ReactiveValue>, V extends Value> */(
  scope /*: Scope */,
  site /*: number */,
  closure /*: Tracked<RenderFn<P, Tracked<V>>> */,
  ...args /*: P */
) /*: Tracked<V> */ {
  return join(
    scope,
    branch(scope, site, APPLY, [closure], () => read(closure), (scope, fn, captures) =>
      fn(scope, captures, ...args),
    ),
  );
}

export function applyHtml/*:: <P extends ReadonlyArray<ReactiveValue>> */(
  scope /*: Scope */,
  site /*: number */,
  closure /*: Tracked<RenderFn<P, Html>> */,
  ...args /*: P */
) /*: Region */ {
  return show(
    scope,
    branch(scope, site, APPLY, [closure], () => read(closure), (scope, fn, captures) =>
      fn(scope, captures, ...args),
    ),
  );
}

export function loopHtml/*:: <T extends Value> */(
  scope /*: Scope */,
  site /*: number */,
  array /*: Tracked<ReadonlyArray<T>> */,
  key /*: Tracked<Fn<[T], Key>> | null */,
  body /*: (scope: Scope, item: Tracked<T>) => Html */,
) /*: Region */ {
  return show(scope, loop(scope, site, array, key, body));
}

export function cell/*:: <T extends StorableValue> */(
  scope /*: Scope */,
  site /*: number */,
  initial /*: () => T */,
) /*: Tracked<Readonly<[T, Fn<[Fn<[T], T>], Unit>]>> */ {
  const loadedValue /*: T | void */ = hotReload?.cell(scope, site);
  const value /*: Writable<T> */ = state(scope, site, loadedValue ?? initial());
  const setter /*: Fn<[Fn<[T], T>], Unit> */ = (update) => {
    write(value, update(read(value)));
    return [];
  };
  return memo(scope, [value], () => [read(value), setter]);
}

export function template(shape /*: ElementShape */) /*: () => DomElement */ {
  let made /*: DomElement | null */ = null;
  return () => {
    if (made === null) made = buildElement(shape);
    const clone = made.cloneNode(true);
    ASSERT(clone instanceof Element, "a template clones to an element");
    return clone;
  };
}

function buildElement(shape /*: ElementShape */) /*: DomElement */ {
  const node =
    shape.length === 4
      ? document.createElementNS("http://www.w3.org/2000/svg", shape[0])
      : document.createElement(shape[0]);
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

export function text(data /*: string */) /*: DomText */ {
  return document.createTextNode(data);
}

export function setText(node /*: DomElement */, data /*: string */) /*: void */ {
  const child = node.firstChild;
  if (child instanceof Text) child.data = data;
  else node.textContent = data;
}

export function setValue(node /*: DomElement */, value /*: string */) /*: void */ {
  if (node.value !== value) node.value = value;
}

export function onInput(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[InputEvent], Unit>> | Fn<[InputEvent], Unit> */,
) /*: void */ {
  inputHandlers.set(node, handler);
}

export function onClick(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[ClickEvent], Unit>> | Fn<[ClickEvent], Unit> */,
) /*: void */ {
  node[clickHandler] = handler;
}

export function interval(
  scope /*: Scope */,
  site /*: number */,
  period /*: Tracked<number> | number */,
  handler /*: Tracked<Fn<[], Unit>> | Fn<[], Unit> */,
) /*: void */ {
  let timer /*: IntervalId | null */ = null;
  let running = -1;
  const fire = () => {
    const run = typeof handler === "function" ? handler : read(handler);
    transaction(() => {
      run();
    });
  };
  const start = (ms /*: number */) => {
    const next = Math.max(ms, 0);
    if (next === running) return;
    if (timer !== null) clearInterval(timer);
    running = next;
    timer = setInterval(fire, next);
    REGISTER_INTERVAL(scope, site, timer);
  };
  if (typeof period === "number") start(period);
  else effect(scope, [period], () => start(read(period)));
  onDispose(scope, () => {
    if (timer !== null) clearInterval(timer);
  });
}

export function show(scope /*: Scope */, html /*: Tracked<Html> */) /*: Region */ {
  const region = new Region();
  effect(scope, [html], () => setRegion(region, read(html)));
  return region;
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
  const ends /*: Array<number> */ = [];
  const previous /*: Array<number> */ = [];
  for (let i = 0; i < positions.length; i++) {
    const position = positions[i];
    if (position < 0) continue;
    let low = 0;
    let high = ends.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (positions[ends[middle]] < position) low = middle + 1;
      else high = middle;
    }
    previous[i] = low > 0 ? ends[low - 1] : -1;
    ends[low] = i;
  }
  const stay = positions.map(() => false);
  for (let i = ends.length > 0 ? ends[ends.length - 1] : -1; i >= 0; i = previous[i]) stay[i] = true;
  let ref /*: DomNode | null */ = end;
  for (let i = nodes.length - 1; i >= 0; i--) {
    const node = nodes[i];
    if (!stay[i] && (positions[i] < 0 || node.nextSibling !== ref)) parent.insertBefore(node, ref);
    ref = node;
  }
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

export function fill(parent /*: DomElement */, html /*: Html */) /*: void */ {
  if (html instanceof Region) {
    ASSERT(html.anchor === null, "a region is attached twice");
    html.anchor = { kind: OWNER, element: parent };
    put(parent, html.html, null);
  } else put(parent, html, null);
}

export function insert(parent /*: DomElement */, start /*: DomComment */, end /*: DomComment */, html /*: Html */) /*: void */ {
  if (html instanceof Region) {
    ASSERT(html.anchor === null, "a region is attached twice");
    html.anchor = { kind: MARKERS, start, end };
    put(parent, html.html, end);
  } else put(parent, html, end);
}

export function arrayFromRange(from /*: number */, until /*: number */) /*: Array<number> */ {
  const out /*: Array<number> */ = [];
  for (let i = from; i < until; i++) out.push(i);
  return out;
}

export function arrayGet/*:: <T extends Value> */(array /*: ReadonlyArray<T> */, index /*: number */) /*: Option<T> */ {
  const item = array[index];
  return item === undefined ? { _tag: "None" } : { _tag: "Some", value: item };
}

export function arrayFind/*:: <T extends Value> */(array /*: ReadonlyArray<T> */, test /*: (item: T) => boolean */) /*: Option<T> */ {
  for (const item of array) {
    if (test(item)) return { _tag: "Some", value: item };
  }
  return { _tag: "None" };
}

export function optionMap/*:: <T extends Value, U extends Value> */(option /*: Option<T> */, f /*: (value: T) => U */) /*: Option<U> */ {
  if (option._tag === "None") return option;
  return { _tag: "Some", value: f(option.value) };
}

export function optionAndThen/*:: <T extends Value, U extends Value> */(option /*: Option<T> */, f /*: (value: T) => Option<U> */) /*: Option<U> */ {
  if (option._tag === "None") return option;
  return f(option.value);
}

export function equals(a /*: StorableValue */, b /*: StorableValue */) /*: boolean */ {
  if (a === b) return true;
  if (typeof a !== "object" || typeof b !== "object") return false;
  if (Array.isArray(a)) {
    if (!Array.isArray(b) || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (!equals(a[i], b[i])) return false;
    return true;
  }
  if (Array.isArray(b)) return false;
  for (const key in a) if (!equals(a[key], b[key])) return false;
  return true;
}

export function floatToInt(value /*: number */) /*: number */ {
  return Math.max(-2147483648, Math.min(2147483647, value)) | 0;
}

export function urlFilter(url /*: string */) /*: string */ {
  const scheme = "javascript:";
  let i = 0;
  while (i < url.length && url.charCodeAt(i) <= 32) i++;
  let matched = 0;
  for (; i < url.length && matched < scheme.length; i++) {
    let code = url.charCodeAt(i);
    if (code === 9 || code === 10 || code === 13) continue;
    if (code >= 65 && code <= 90) code |= 32;
    if (code !== scheme.charCodeAt(matched)) return url;
    matched++;
  }
  return matched === scheme.length ? "about:invalid#unsafe-url" : url;
}

export function encodeUriComponent(string /*: string */) /*: string */ {
  const encoded = encodeURIComponent(string);
  let out = "";
  let start = 0;
  for (let i = 0; i < encoded.length; i++) {
    let escape;
    switch (encoded.charCodeAt(i)) {
      case 33: escape = "%21"; break;
      case 39: escape = "%27"; break;
      case 40: escape = "%28"; break;
      case 41: escape = "%29"; break;
      case 42: escape = "%2A"; break;
      default: continue;
    }
    out += encoded.slice(start, i) + escape;
    start = i + 1;
  }
  return start === 0 ? encoded : out + encoded.slice(start);
}

export function intDivide(left /*: number */, right /*: number */) /*: number */ {
  return right === 0 ? 0 : Math.floor(left / right) | 0;
}

export function intRemainder(left /*: number */, right /*: number */) /*: number */ {
  return right === 0 ? left : (left - right * Math.floor(left / right)) | 0;
}

export function program/*:: <A> */(args /*: A */, entry /*: (scope: Scope, args: A) => Html */) /*: Program */ {
  return (scope) => entry(scope, args);
}

export function createRoot(container /*: DomElement */) /*: Root */ {
  const start = document.createComment("");
  const end = document.createComment("");
  container.appendChild(start);
  container.appendChild(end);
  container.addEventListener("click", (event /*: DomEvent */) => dispatchClick(container, event));
  container.addEventListener("input", (event /*: DomEvent */) => dispatchInput(event));
  let loaded /*: { readonly scope: Scope, dispose(): void, ... } | null */ = null;
  return {
    load(program) {
      const previous = loaded?.scope ?? null;
      const next = hotReload?.load(previous, () => createRootScope(program)) ?? createRootScope(program);
      loaded?.dispose();
      loaded = next;
      for (let node = start.nextSibling; node !== end; ) {
        ASSERT(node !== null, "a root's start comes after its end");
        const after = node.nextSibling;
        container.removeChild(node);
        node = after;
      }
      insert(container, start, end, next.value);
    },
  };
}

function dispatchClick(container /*: DomElement */, event /*: DomEvent */) /*: void */ {
  const target = event.target;
  ASSERT(target instanceof Node, "a click has no target node");
  const handlers /*: Array<Fn<[ClickEvent], Unit>> */ = [];
  for (let node /*: DomNode | null */ = target; node !== container; node = node.parentNode) {
    ASSERT(node !== null, "a click target is outside the container");
    const click = node[clickHandler];
    if (typeof click === "function") handlers.push(click);
    else if (click) handlers.push(read(click));
  }
  let stopped = false;
  const clickEvent /*: ClickEvent */ = {
    shift: event.shiftKey,
    ctrl: event.ctrlKey,
    alt: event.altKey,
    meta: event.metaKey,
    prevent_default: () => {
      event.preventDefault();
      return [];
    },
    stop_propagation: () => {
      stopped = true;
      event.stopPropagation();
      return [];
    },
  };
  transaction(() => {
    for (let i = 0; i < handlers.length; i++) {
      handlers[i](clickEvent);
      if (stopped) break;
    }
  });
}

function dispatchInput(event /*: DomEvent */) /*: void */ {
  const target = event.target;
  ASSERT(target instanceof Element, "an input has no target element");
  const handler = inputHandlers.get(target);
  if (handler === undefined) return;
  const run = typeof handler === "function" ? handler : read(handler);
  const inputEvent /*: InputEvent */ = { value: target.value, checked: target.checked };
  transaction(() => {
    run(inputEvent);
  });
}
