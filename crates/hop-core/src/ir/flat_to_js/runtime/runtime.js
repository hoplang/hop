// @flow strict

import { read, write, transaction, idle } from "./signals.js";
import { createRootScope, storeState, memo, effect, onDispose, join, branch, loop, ARM, APPLY } from "./scopes.js";
import { ASSERT } from "./probes.js";
export { read, constant } from "./signals.js";
export { memo, effect, createCallScope, createArmScope, each } from "./scopes.js";
export { arrayFromRange, arrayGet, arrayFind, optionMap, optionAndThen, equals, floatToInt, urlFilter, encodeUriComponent, stringLength, stringSlice, intDivide, intRemainder } from "./stdlib.js";

/*::
import type { Tracked, Writable } from "./signals.js";
import type { Key, Scope } from "./scopes.js";
import type { Option, StorableValue } from "./stdlib.js";
export type { Option } from "./stdlib.js";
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
declare class DomKeyboardEvent extends DomEvent {
  readonly key: string;
  readonly code: string;
  readonly repeat: boolean;
  readonly isComposing: boolean;
}
declare class DomInputEvent extends DomEvent {
  readonly data?: string | null;
  readonly inputType?: string;
  readonly isComposing?: boolean;
}
declare class DomNode extends DomEventTarget {
  readonly parentNode: DomNode | null;
  readonly nextSibling: DomNode | null;
  readonly firstChild: DomNode | null;
  cloneNode(deep: boolean): DomNode;
  insertBefore(node: DomNode, before: DomNode | null): DomNode;
  removeChild(child: DomNode): DomNode;
  [key: symbol]: Tracked<Fn<[PointerEvent], Unit>> | Fn<[PointerEvent], Unit> | void;
}
declare class DomText extends DomNode {
  data: string;
}
declare class DomComment extends DomNode {
  readonly data: string;
}
declare class DomElement extends DomNode {
  readonly localName: string;
  textContent: string;
  value: string;
  checked: boolean;
  appendChild(node: DomNode): DomNode;
  setAttribute(name: string, value: string): void;
  removeAttribute(name: string): void;
  toggleAttribute(name: string, force: boolean): boolean;
  addEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void;
  addEventListener(type: "input", listener: (event: DomInputEvent) => void): void;
  addEventListener(type: string, listener: (event: DomEvent) => void): void;
}
declare var Node: typeof DomNode;
declare var Element: typeof DomElement;
declare var Text: typeof DomText;
declare var Comment: typeof DomComment;
declare opaque type IntervalId;
declare function setInterval(callback: () => void, ms: number): IntervalId;
declare function clearInterval(id: IntervalId): void;

declare var window: {
  addEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void,
  removeEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void,
  ...
};
declare var document: {
  readonly head: DomElement,
  readonly body: DomElement,
  createTextNode(data: string): DomText,
  createComment(data: string): DomComment,
  createElement(tag: string): DomElement,
  createElementNS(namespace: string, tag: string): DomElement,
  ...
};
*/

/*::
type Unit = Readonly<[]>;
type PointerEvent = {
  readonly shift_key: boolean,
  readonly ctrl_key: boolean,
  readonly alt_key: boolean,
  readonly meta_key: boolean,
  readonly prevent_default: Fn<[], Unit>,
  readonly stop_propagation: Fn<[], Unit>,
};
type KeyboardEvent = {
  readonly key: string,
  readonly code: string,
  readonly shift_key: boolean,
  readonly ctrl_key: boolean,
  readonly alt_key: boolean,
  readonly meta_key: boolean,
  readonly repeat: boolean,
  readonly is_composing: boolean,
  readonly prevent_default: Fn<[], Unit>,
  readonly stop_propagation: Fn<[], Unit>,
};
type FocusEvent = { readonly stop_propagation: Fn<[], Unit> };
type InputEvent = {
  readonly data: Option<string>,
  readonly input_type: string,
  readonly is_composing: boolean,
  readonly target_value: string,
  readonly target_checked: boolean,
};
type Value =
  | string
  | number
  | boolean
  | Option<Value>
  | ReadonlyArray<Value>
  | { readonly [key: string]: Value }
  | Fn<empty, PureValue>
  | RenderFn<empty, ReactiveValue>;
type Anchor = { readonly start: DomComment, readonly end: DomComment };
type Slot = { readonly start: DomComment, readonly end: DomComment, readonly html: Html };
type PureValue = Value | Html;
type ReactiveValue = Tracked<Value> | Html;
type Inputs<D extends ReadonlyArray<Value>> = { readonly [K in keyof D]: Tracked<D[K]> };
opaque type Arm<out R extends ReactiveValue> = Readonly<[number, (scope: Scope, inputs: any) => R, ReadonlyArray<Value>]>; // flowlint-line unclear-type:off
export type Fn<in P extends ReadonlyArray<PureValue>, out R extends PureValue> = (...args: P) => R;
export opaque type RenderFn<in P extends ReadonlyArray<ReactiveValue>, out R extends ReactiveValue> = Readonly<
  [number, (scope: Scope, captures: any, ...args: P) => R, ReadonlyArray<Value>], // flowlint-line unclear-type:off
>;
export type Html = DomNode | Region | Slot | (() => DomNode | Slot) | ReadonlyArray<Html>;
export type Island = (scope: Scope, args: empty) => Html;
export type { DomComment, DomElement, DomText };
type Shape = ElementShape | string | Readonly<[string]>;
type ElementShape =
  | Readonly<[string, ReadonlyArray<string>, ReadonlyArray<Shape>]>
  | Readonly<[string, ReadonlyArray<string>, ReadonlyArray<Shape>, true]>;
*/

const MARKER_OPEN = "[";
const MARKER_CLOSE = "]";
const MARKER_ISLAND_OPEN = "(";
const MARKER_ISLAND_CLOSE = ")";

let hydrating = false;
let cursor /*: DomNode | null */ = null;

const clickHandler /*: symbol */ = Symbol();

const inputHandlers /*: WeakMap<DomElement, Tracked<Fn<[InputEvent], Unit>> | Fn<[InputEvent], Unit>> */ =
  new WeakMap();

const focusinHandlers /*: WeakMap<DomNode, Tracked<Fn<[FocusEvent], Unit>> | Fn<[FocusEvent], Unit>> */ =
  new WeakMap();

const focusoutHandlers /*: WeakMap<DomNode, Tracked<Fn<[FocusEvent], Unit>> | Fn<[FocusEvent], Unit>> */ =
  new WeakMap();

const keydownHandlers /*: WeakMap<DomNode, Tracked<Fn<[KeyboardEvent], Unit>> | Fn<[KeyboardEvent], Unit>> */ =
  new WeakMap();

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

export function state/*:: <T extends StorableValue> */(
  scope /*: Scope */,
  site /*: number */,
  initial /*: T */,
) /*: Tracked<Readonly<[T, Fn<[Fn<[T], T>], Unit>]>> */ {
  const value /*: Writable<T> */ = storeState(scope, site, initial);
  const setter /*: Fn<[Fn<[T], T>], Unit> */ = (update) => {
    write(value, update(read(value)));
    return [];
  };
  return memo(scope, [value], () => [read(value), setter]);
}

export function template(shape /*: ElementShape */) /*: () => DomElement */ {
  let made /*: DomElement | null */ = null;
  return () => {
    if (hydrating) {
      const node = cursor;
      ASSERT(node instanceof Element && node.localName === shape[0], "the server wrote the element the client claims");
      cursor = node.nextSibling;
      return node;
    }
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
    if (typeof child === "string") node.appendChild(document.createTextNode(child));
    else if (child.length === 1) node.appendChild(document.createComment(child[0]));
    else node.appendChild(buildElement(child));
  }
  return node;
}

export function text(data /*: string */) /*: DomText */ {
  const node = cursor;
  if (hydrating && node instanceof Text) {
    ASSERT(node.data === data, "the server wrote the text the client claims");
    cursor = node.nextSibling;
    return node;
  }
  return document.createTextNode(data);
}

export function textAt(parent /*: DomNode */, node /*: DomNode | null */) /*: DomText */ {
  if (node instanceof Text) return node;
  const empty = document.createTextNode("");
  parent.insertBefore(empty, node);
  return empty;
}

export function comment(data /*: string */) /*: DomComment */ {
  if (!hydrating) return document.createComment(data);
  const node = cursor;
  ASSERT(node instanceof Comment && (node.data === data || (data === MARKER_ISLAND_OPEN && node.data.startsWith(data))), "the server wrote the marker the client claims");
  cursor = node.nextSibling;
  return node;
}

export function closeOf(open /*: DomComment */) /*: DomComment */ {
  const island = open.data.startsWith(MARKER_ISLAND_OPEN);
  const close = island ? MARKER_ISLAND_CLOSE : MARKER_CLOSE;
  let depth = 0;
  let node = open.nextSibling;
  while (!(node instanceof Comment && node.data === close && depth === 0)) {
    ASSERT(node !== null, "a slot closes");
    if (node instanceof Comment && (island ? node.data.startsWith(MARKER_ISLAND_OPEN) : node.data === MARKER_OPEN)) depth++;
    else if (node instanceof Comment && node.data === close) depth--;
    node = node.nextSibling;
  }
  return node;
}

export function lazy/*:: <N extends DomNode | Slot> */(make /*: () => N */) /*: () => N */ {
  let made /*: N | null */ = null;
  return () => {
    if (made === null) made = make();
    return made;
  };
}

function markedSlot(open /*: string */, close /*: string */, html /*: Html */) /*: Slot */ {
  const start = comment(open);
  const end = hydrating ? closeOf(start) : document.createComment(close);
  return { start, end, html };
}

export function slot(html /*: Html */) /*: () => Slot */ {
  return lazy(() => markedSlot(MARKER_OPEN, MARKER_CLOSE, html));
}

export function island(html /*: Html */) /*: () => Slot */ {
  return lazy(() => markedSlot(MARKER_ISLAND_OPEN, MARKER_ISLAND_CLOSE, html));
}

export function setText(node /*: DomElement */, data /*: string */) /*: void */ {
  const child = node.firstChild;
  if (child instanceof Text) child.data = data;
  else node.textContent = data;
}

export function setValue(node /*: DomElement */, value /*: string */) /*: void */ {
  if (hydrating) node.removeAttribute("value");
  if (node.value !== value) node.value = value;
}

export function setChecked(node /*: DomElement */, checked /*: boolean */) /*: void */ {
  if (hydrating) node.removeAttribute("checked");
  node.checked = checked;
}

export function onInput(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[InputEvent], Unit>> | Fn<[InputEvent], Unit> */,
) /*: void */ {
  inputHandlers.set(node, handler);
}

export function onClick(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[PointerEvent], Unit>> | Fn<[PointerEvent], Unit> */,
) /*: void */ {
  node[clickHandler] = handler;
}

export function onFocusin(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[FocusEvent], Unit>> | Fn<[FocusEvent], Unit> */,
) /*: void */ {
  focusinHandlers.set(node, handler);
}

export function onFocusout(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[FocusEvent], Unit>> | Fn<[FocusEvent], Unit> */,
) /*: void */ {
  focusoutHandlers.set(node, handler);
}

export function onKeydown(
  node /*: DomElement */,
  handler /*: Tracked<Fn<[KeyboardEvent], Unit>> | Fn<[KeyboardEvent], Unit> */,
) /*: void */ {
  keydownHandlers.set(node, handler);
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
  };
  if (typeof period === "number") start(period);
  else effect(scope, [period], () => start(read(period)));
  onDispose(scope, () => {
    if (timer !== null) clearInterval(timer);
  });
}

export function keydownListener(
  scope /*: Scope */,
  handler /*: Tracked<Fn<[KeyboardEvent], Unit>> | Fn<[KeyboardEvent], Unit> */,
) /*: void */ {
  const listener = (event /*: DomKeyboardEvent */) => {
    if (!idle()) return;
    const run = typeof handler === "function" ? handler : read(handler);
    const argument = keyboardEvent(event, () => {
      event.stopPropagation();
      return [];
    });
    transaction(() => {
      run(argument);
    });
  };
  window.addEventListener("keydown", listener);
  onDispose(scope, () => window.removeEventListener("keydown", listener));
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
  const { start, end } = anchor;
  const parent = end.parentNode;
  if (parent === null) return;
  const nodes = flatten(html);
  const wanted = new Set(nodes);
  for (let node = start.nextSibling; node !== end; ) {
    ASSERT(node !== null, "a region's start comes after its end");
    const next = node.nextSibling;
    if (!wanted.has(node)) parent.removeChild(node);
    node = next;
  }
  const first = start.nextSibling;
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
  ASSERT(!(html instanceof Region), "a region sits in a slot");
  if (typeof html === "function") flatten(html(), out);
  else if (Array.isArray(html)) for (let i = 0; i < html.length; i++) flatten(html[i], out);
  else if (html instanceof Node) out.push(html);
  else {
    out.push(html.start);
    const content = html.html;
    if (content instanceof Region) {
      content.anchor = { start: html.start, end: html.end };
      flatten(content.html, out);
    } else flatten(content, out);
    out.push(html.end);
  }
  return out;
}

function put(parent /*: DomNode */, html /*: Html */, before /*: DomNode | null */) /*: void */ {
  ASSERT(!(html instanceof Region), "a region sits in a slot");
  if (typeof html === "function") put(parent, html(), before);
  else if (Array.isArray(html)) for (let i = 0; i < html.length; i++) put(parent, html[i], before);
  else if (html instanceof Node) {
    if (!hydrating) parent.insertBefore(html, before);
    else if (html.parentNode === null) parent.insertBefore(html, cursor);
  } else if (!hydrating) {
    parent.insertBefore(html.start, before);
    parent.insertBefore(html.end, before);
    insert(parent, html.start, html.end, html.html);
  } else {
    insert(parent, html.start, html.end, html.html);
    cursor = html.end.nextSibling;
  }
}

export function insert(parent /*: DomNode */, start /*: DomComment */, end /*: DomComment */, html /*: Html */) /*: void */ {
  const outer = cursor;
  if (hydrating) cursor = start.nextSibling;
  if (html instanceof Region) {
    html.anchor = { start, end };
    put(parent, html.html, end);
  } else put(parent, html, end);
  ASSERT(!hydrating || cursor === end, "the client claims everything the server wrote in a slot");
  cursor = outer;
}

function parseIslandArgs/*:: <A> */(text /*: string */) /*: A */ {
  const view = new DataView(new ArrayBuffer(8));
  return JSON.parse(text, (key /*: string */, value /*: unknown */) /*: unknown */ => {
    if (typeof value !== "object" || value === null || typeof value.$f !== "string") return value;
    const bits = value.$f;
    view.setUint32(0, parseInt(bits.slice(0, 8), 16));
    view.setUint32(4, parseInt(bits.slice(8), 16));
    return view.getFloat64(0);
  });
}

export function start(islands /*: { readonly [key: string]: Island } */) /*: { dispose(): void } */ {
  const body = document.body;
  body.addEventListener("click", (event /*: DomEvent */) =>
    dispatch(body, event, (node) => node[clickHandler], (stop) => ({
      shift_key: event.shiftKey,
      ctrl_key: event.ctrlKey,
      alt_key: event.altKey,
      meta_key: event.metaKey,
      prevent_default: () => {
        event.preventDefault();
        return [];
      },
      stop_propagation: stop,
    })),
  );
  body.addEventListener("keydown", (event /*: DomKeyboardEvent */) =>
    dispatch(body, event, (node) => keydownHandlers.get(node), (stop) => keyboardEvent(event, stop)),
  );
  body.addEventListener("focusin", (event /*: DomEvent */) =>
    dispatch(body, event, (node) => focusinHandlers.get(node), (stop) => ({ stop_propagation: stop })),
  );
  body.addEventListener("focusout", (event /*: DomEvent */) =>
    dispatch(body, event, (node) => focusoutHandlers.get(node), (stop) => ({ stop_propagation: stop })),
  );
  body.addEventListener("input", (event /*: DomInputEvent */) => dispatchInput(event));
  const roots /*: Array<{ dispose(): void, ... }> */ = [];
  mountIslands(body, islands, roots);
  return { dispose: () => roots.forEach((root) => root.dispose()) };
}

function mountIslands(
  parent /*: DomNode */,
  islands /*: { readonly [key: string]: Island } */,
  roots /*: Array<{ dispose(): void, ... }> */,
) /*: void */ {
  for (let node = parent.firstChild; node !== null; node = node.nextSibling) {
    if (node instanceof Element) mountIslands(node, islands, roots);
    else if (node instanceof Comment && node.data.startsWith(MARKER_ISLAND_OPEN)) {
      const payload = node.data.indexOf("[");
      const island = islands[node.data.slice(MARKER_ISLAND_OPEN.length, payload)];
      ASSERT(island !== undefined, "the module has the island the server wrote");
      const [args] = parseIslandArgs/*:: <[empty]> */(node.data.slice(payload));
      const close = closeOf(node);
      const root = createRootScope((scope) => island(scope, args));
      roots.push(root);
      hydrating = true;
      insert(parent, node, close, root.value);
      hydrating = false;
      node = close;
    }
  }
}

function keyboardEvent(event /*: DomKeyboardEvent */, stop /*: Fn<[], Unit> */) /*: KeyboardEvent */ {
  return {
    key: event.key,
    code: event.code,
    shift_key: event.shiftKey,
    ctrl_key: event.ctrlKey,
    alt_key: event.altKey,
    meta_key: event.metaKey,
    repeat: event.repeat,
    is_composing: event.isComposing,
    prevent_default: () => {
      event.preventDefault();
      return [];
    },
    stop_propagation: stop,
  };
}

function dispatch/*:: <E extends Value> */(
  container /*: DomElement */,
  event /*: DomEvent */,
  handlerOf /*: (node: DomNode) => Tracked<Fn<[E], Unit>> | Fn<[E], Unit> | void */,
  payload /*: (stop: Fn<[], Unit>) => E */,
) /*: void */ {
  if (!idle()) return;
  const target = event.target;
  ASSERT(target instanceof Node, "an event has no target node");
  const handlers /*: Array<Fn<[E], Unit>> */ = [];
  for (let node /*: DomNode | null */ = target; node !== container; node = node.parentNode) {
    ASSERT(node !== null, "an event target is outside the container");
    const handler = handlerOf(node);
    if (typeof handler === "function") handlers.push(handler);
    else if (handler) handlers.push(read(handler));
  }
  let stopped = false;
  const argument = payload(() => {
    stopped = true;
    event.stopPropagation();
    return [];
  });
  transaction(() => {
    for (let i = 0; i < handlers.length; i++) {
      handlers[i](argument);
      if (stopped) break;
    }
  });
}

function dispatchInput(event /*: DomInputEvent */) /*: void */ {
  if (!idle()) return;
  const target = event.target;
  ASSERT(target instanceof Element, "an input has no target element");
  const handler = inputHandlers.get(target);
  if (handler === undefined) return;
  const run = typeof handler === "function" ? handler : read(handler);
  const data = event.data;
  const inputEvent /*: InputEvent */ = {
    data: typeof data === "string" ? { _tag: "Some", value: data.toWellFormed() } : { _tag: "None" },
    input_type: event.inputType ?? "",
    is_composing: event.isComposing === true,
    target_value: target.value.toWellFormed(),
    target_checked: target.checked === true,
  };
  transaction(() => {
    run(inputEvent);
  });
}
