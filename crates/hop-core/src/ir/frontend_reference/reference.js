// @flow strict

import { ASSERT } from "/hop/probes.js";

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
  readonly childNodes: { readonly length: number, readonly [index: number]: DomNode, @@iterator(): Iterator<DomNode> };
  insertBefore(node: DomNode, before: DomNode | null): DomNode;
  removeChild(child: DomNode): DomNode;
}
declare class DomElement extends DomNode {
  value: string;
  checked: boolean;
  setAttribute(name: string, value: string): void;
  removeAttribute(name: string): void;
  addEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void;
  addEventListener(type: "input", listener: (event: DomInputEvent) => void): void;
  addEventListener(type: "click" | "focusin" | "focusout", listener: (event: DomEvent) => void): void;
}
declare var Element: typeof DomElement;
declare opaque type Timer;
declare function setInterval(callback: () => void, ms: number): Timer;
declare function clearInterval(timer: Timer): void;
declare var window: {
  addEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void,
  removeEventListener(type: "keydown", listener: (event: DomKeyboardEvent) => void): void,
  ...
};
declare var document: {
  createTextNode(data: string): DomNode,
  createElement(tag: string): DomElement,
  createElementNS(namespace: string, tag: string): DomElement,
  ...
};
*/

/*::
type Key = string | number;
type Step =
  | { readonly kind: "call", readonly site: number }
  | { readonly kind: "arm", readonly site: number, readonly arm: number }
  | { readonly kind: "iteration", readonly site: number, readonly key: Key, readonly occurrence: number }
  | { readonly kind: "apply", readonly site: number, readonly lambda: number };
type Scope = { readonly path: ReadonlyArray<Step>, readonly page: Page, readonly next: Render | null };
type Element = {
  readonly node: DomElement,
  readonly attributes: ReadonlyArray<Attribute>,
  readonly children: Html,
  readonly value: string | void,
  readonly checked: boolean | void,
  readonly onClick: Closure | void,
  readonly onInput: Closure | void,
  readonly onKeydown: Closure | void,
  readonly onFocusin: Closure | void,
  readonly onFocusout: Closure | void,
};
type Attribute = Readonly<[string, string | null]>;
type Html = string | Element | ReadonlyArray<Html>;
type Binding =
  | { readonly kind: "state", value: unknown }
  | { readonly kind: "element", readonly element: Element }
  | { readonly kind: "effect", readonly handler: Closure, readonly start: () => () => void, stop: (() => void) | null };
type Render = Map<string, Binding>;
type Closure = (scope: Scope, ...args: ReadonlyArray<any>) => unknown; // flowlint-line unclear-type:off
type Page = {
  readonly container: DomElement,
  readonly entry: (scope: Scope, args: {...}) => Html,
  readonly args: {...},
  latest: Render,
};
*/

const SVG = "http://www.w3.org/2000/svg";

const lambdas /*: WeakMap<Closure, number> */ = new WeakMap();

const elements /*: WeakMap<DomNode, Element> */ = new WeakMap();

export function step(scope /*: Scope */, taken /*: Step */) /*: Scope */ {
  return { ...scope, path: [...scope.path, taken] };
}

export function lambda(id /*: number */, closure /*: Closure */) /*: Closure */ {
  lambdas.set(closure, id);
  return closure;
}

export function apply(scope /*: Scope */, site /*: number */, closure /*: Closure */, ...args /*: ReadonlyArray<unknown> */) /*: unknown */ {
  const id = lambdas.get(closure);
  return closure(id === undefined ? scope : step(scope, { kind: "apply", site, lambda: id }), ...args);
}

function bind(scope /*: Scope */, site /*: number | string */) /*: { readonly id: string, readonly kept: Binding | void, readonly next: Render } */ {
  const { next } = scope;
  ASSERT(next !== null, "binding should only happen during a render");
  const id = JSON.stringify({ path: scope.path, site });
  ASSERT(!next.has(id), "identity should be bound at most once per render");
  return { id, kept: scope.page.latest.get(id), next };
}

export function each(
  scope /*: Scope */,
  site /*: number */,
  array /*: ReadonlyArray<unknown> */,
  key /*: Closure | null */,
  body /*: (scope: Scope, item: unknown) => Html */,
) /*: Array<Html> */ {
  const occurrences /*: Map<Key, number> */ = new Map();
  return array.map((item, index) => {
    const id = key === null ? index : key(scope, item);
    ASSERT(typeof id === "string" || typeof id === "number", "key should be an Int or a String");
    const occurrence = occurrences.get(id) ?? 0;
    occurrences.set(id, occurrence + 1);
    return body(step(scope, { kind: "iteration", site, key: id, occurrence }), item);
  });
}

export function state(scope /*: Scope */, site /*: number */, initial /*: unknown */) /*: Readonly<[unknown, Closure]> */ {
  const { id, kept, next } = bind(scope, site);
  const value = kept?.kind === "state" ? kept.value : initial;
  next.set(id, { kind: "state", value });
  const { page } = scope;
  const setter = (_ /*: Scope */, update /*: Closure */) => {
    const latest = page.latest.get(id);
    ASSERT(latest?.kind === "state", "setter should target a state bound by the latest render");
    latest.value = update({ path: [], page, next: null }, latest.value);
    return [];
  };
  return [value, setter];
}

function effect(
  scope /*: Scope */,
  site /*: number | string */,
  handler /*: Closure */,
  start /*: (fire: (...args: ReadonlyArray<unknown>) => void) => () => void */,
) /*: Readonly<[]> */ {
  const { id, kept, next } = bind(scope, site);
  const { page } = scope;
  const fire = (...args /*: ReadonlyArray<unknown> */) => {
    if (rendering) return;
    const latest = page.latest.get(id);
    ASSERT(latest?.kind === "effect", "effect should fire for a binding declared by the latest render");
    latest.handler({ path: [], page, next: null }, ...args);
    render(page);
  };
  const stop = kept?.kind === "effect" ? kept.stop : null;
  next.set(id, { kind: "effect", handler, start: () => start(fire), stop });
  return [];
}

export function interval(scope /*: Scope */, site /*: number */, period /*: number */, handler /*: Closure */) /*: Readonly<[]> */ {
  const ms = Math.max(period, 0);
  return effect(scope, `${site}@${ms}`, handler, (fire) => {
    const timer = setInterval(() => fire(), ms);
    return () => clearInterval(timer);
  });
}

export function keydownListener(scope /*: Scope */, site /*: number */, handler /*: Closure */) /*: Readonly<[]> */ {
  return effect(scope, site, handler, (fire) => {
    const listener = (event /*: DomKeyboardEvent */) => fire(keyboardEvent(event, () => event.stopPropagation()));
    window.addEventListener("keydown", listener);
    return () => window.removeEventListener("keydown", listener);
  });
}

export function element(
  scope /*: Scope */,
  site /*: number */,
  {
    tag,
    svg = false,
    attributes = [],
    children = [],
    value,
    checked,
    onClick,
    onInput,
    onKeydown,
    onFocusin,
    onFocusout,
  } /*: {
    readonly tag: string,
    readonly svg?: boolean,
    readonly attributes?: ReadonlyArray<Attribute>,
    readonly children?: Html,
    readonly value?: string,
    readonly checked?: boolean,
    readonly onClick?: Closure,
    readonly onInput?: Closure,
    readonly onKeydown?: Closure,
    readonly onFocusin?: Closure,
    readonly onFocusout?: Closure,
  } */,
) /*: Html */ {
  const { id, kept, next } = bind(scope, site);
  const node = kept?.kind === "element" ? kept.element.node : svg ? document.createElementNS(SVG, tag) : document.createElement(tag);
  const element /*: Element */ = {
    node,
    attributes,
    children,
    value,
    checked,
    onClick,
    onInput,
    onKeydown,
    onFocusin,
    onFocusout,
  };
  next.set(id, { kind: "element", element });
  elements.set(node, element);
  return element;
}

export function mount(container /*: DomElement */, entry /*: (scope: Scope, args: {...}) => Html */, args /*: {...} */) /*: Page */ {
  const page /*: Page */ = { container, entry, args, latest: new Map() };
  container.addEventListener("click", (event) => onClick(page, event));
  container.addEventListener("input", (event) => onInput(page, event));
  container.addEventListener("keydown", (event) => onKeydown(page, event));
  container.addEventListener("focusin", (event) => onFocus(page, event, (element) => element.onFocusin));
  container.addEventListener("focusout", (event) => onFocus(page, event, (element) => element.onFocusout));
  render(page);
  return page;
}

let rendering = false;

function render(page /*: Page */) /*: void */ {
  rendering = true;
  const next /*: Render */ = new Map();
  const tree = page.entry({ path: [], page, next }, page.args);
  show(page, next, tree);
  // Stop the effects this render no longer declares.
  for (const [id, binding] of page.latest) {
    if (binding.kind !== "effect" || next.has(id)) continue;
    ASSERT(binding.stop !== null, "declared effect should have been started by the render");
    binding.stop();
  }
  page.latest = next;
  // Start the effects this render declares for the first time.
  for (const binding of next.values()) {
    if (binding.kind === "effect" && binding.stop === null) binding.stop = binding.start();
  }
  rendering = false;
}

function show(page /*: Page */, next /*: Render */, tree /*: Html */) /*: void */ {
  const placed /*: Set<DomNode> */ = new Set();
  const writeAttributes = (shown /*: Element | void */, element /*: Element */) /*: void */ => {
    const was = new Map(shown?.attributes ?? []);
    const now = new Map(element.attributes);
    for (const name of new Set([...was.keys(), ...now.keys()])) {
      const value = now.get(name) ?? null;
      if (value === (was.get(name) ?? null)) continue;
      if (value === null) element.node.removeAttribute(name);
      else element.node.setAttribute(name, value);
    }
  };
  const placeChildren = (parent /*: DomNode */, html /*: Html */) /*: void */ => {
    const wanted /*: Array<DomNode> */ = [];
    const collect = (html /*: Html */) /*: void */ => {
      if (Array.isArray(html)) {
        for (const part of html) collect(part);
        return;
      }
      if (typeof html === "string") {
        wanted.push(document.createTextNode(html));
        return;
      }
      ASSERT(!placed.has(html.node), "element should appear at most once in the rendered tree");
      placed.add(html.node);
      wanted.push(html.node);
    };
    collect(html);
    for (let i = 0; i < wanted.length; i++) {
      const current = parent.childNodes[i] ?? null;
      if (current !== wanted[i]) parent.insertBefore(wanted[i], current);
    }
    while (parent.childNodes.length > wanted.length) parent.removeChild(parent.childNodes[wanted.length]);
  };
  for (const [id, binding] of next) {
    if (binding.kind !== "element") continue;
    const before = page.latest.get(id);
    const shown = before?.kind === "element" ? before.element : undefined;
    const { element } = binding;
    writeAttributes(shown, element);
    if (element.value !== undefined && element.value !== shown?.value) element.node.value = element.value;
    if (element.checked !== undefined && element.checked !== shown?.checked) element.node.checked = element.checked;
    placeChildren(element.node, element.children);
  }
  placeChildren(page.container, tree);
}

function onClick(page /*: Page */, event /*: DomEvent */) /*: void */ {
  if (rendering) return;
  const target = event.target;
  ASSERT(target instanceof Element, "target should be an Element");
  const handlers /*: Array<Closure> */ = [];
  for (let node /*: DomNode | null */ = target; node !== null && node !== page.container; node = node.parentNode) {
    const handler = elements.get(node)?.onClick;
    if (handler !== undefined) handlers.push(handler);
  }
  let stopped = false;
  const click = {
    shift_key: event.shiftKey,
    ctrl_key: event.ctrlKey,
    alt_key: event.altKey,
    meta_key: event.metaKey,
    prevent_default: () => {
      event.preventDefault();
      return [];
    },
    stop_propagation: () => {
      stopped = true;
      return [];
    },
  };
  for (const handler of handlers) {
    handler({ path: [], page, next: null }, click);
    if (stopped) break;
  }
  render(page);
}

function onFocus(page /*: Page */, event /*: DomEvent */, handlerOf /*: (element: Element) => Closure | void */) /*: void */ {
  if (rendering) return;
  const target = event.target;
  ASSERT(target instanceof Element, "target should be an Element");
  const handlers /*: Array<Closure> */ = [];
  for (let node /*: DomNode | null */ = target; node !== null && node !== page.container; node = node.parentNode) {
    const element = elements.get(node);
    const handler = element === undefined ? undefined : handlerOf(element);
    if (handler !== undefined) handlers.push(handler);
  }
  let stopped = false;
  const focus = {
    stop_propagation: () => {
      stopped = true;
      event.stopPropagation();
      return [];
    },
  };
  for (const handler of handlers) {
    handler({ path: [], page, next: null }, focus);
    if (stopped) break;
  }
  render(page);
}

function onKeydown(page /*: Page */, event /*: DomKeyboardEvent */) /*: void */ {
  if (rendering) return;
  const target = event.target;
  ASSERT(target instanceof Element, "target should be an Element");
  const handlers /*: Array<Closure> */ = [];
  for (let node /*: DomNode | null */ = target; node !== null && node !== page.container; node = node.parentNode) {
    const handler = elements.get(node)?.onKeydown;
    if (handler !== undefined) handlers.push(handler);
  }
  let stopped = false;
  const keydown = keyboardEvent(event, () => {
    stopped = true;
    event.stopPropagation();
  });
  for (const handler of handlers) {
    handler({ path: [], page, next: null }, keydown);
    if (stopped) break;
  }
  render(page);
}

function onInput(page /*: Page */, event /*: DomInputEvent */) /*: void */ {
  if (rendering) return;
  const target = event.target;
  ASSERT(target instanceof Element, "target should be an Element");
  const handler = elements.get(target)?.onInput;
  if (handler !== undefined) {
    const data = event.data;
    handler(
      { path: [], page, next: null },
      {
        data: typeof data === "string" ? { _tag: "Some", value: data.toWellFormed() } : { _tag: "None" },
        input_type: event.inputType ?? "",
        is_composing: event.isComposing === true,
        target_value: target.value.toWellFormed(),
        target_checked: target.checked === true,
      },
    );
  }
  render(page);
}

function keyboardEvent(event /*: DomKeyboardEvent */, stop /*: () => void */) /*: {...} */ {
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
    stop_propagation: () => {
      stop();
      return [];
    },
  };
}
