// @flow strict

/*::
declare class DomNodeList<out T> {
  readonly length: number;
  readonly [index: number]: T;
  [Symbol.iterator](): Iterator<T>;
}
declare class DomAttr {
  readonly name: string;
  readonly value: string;
}
declare class DomEventTarget {}
declare class DomEvent {
  constructor(type: string, init: { readonly bubbles: boolean, readonly cancelable?: boolean }): void;
}
declare var Event: typeof DomEvent;
declare var MouseEvent: typeof DomEvent;
export type KeyInit = {
  readonly key: string,
  readonly code: string,
  readonly shiftKey: boolean,
  readonly ctrlKey: boolean,
  readonly altKey: boolean,
  readonly metaKey: boolean,
  readonly repeat: boolean,
  readonly isComposing: boolean,
};
declare class DomKeyboardEvent extends DomEvent {
  constructor(type: "keydown", init: { ...KeyInit, readonly bubbles: boolean, readonly cancelable: boolean }): void;
}
declare var KeyboardEvent: typeof DomKeyboardEvent;
declare class DomInputEvent extends DomEvent {
  constructor(type: "input", init: { readonly bubbles: boolean, readonly inputType: string, readonly data: string }): void;
}
declare var InputEvent: typeof DomInputEvent;
declare class DomFocusEvent extends DomEvent {
  constructor(type: "focusin" | "focusout", init: { readonly bubbles: boolean }): void;
}
declare var FocusEvent: typeof DomFocusEvent;
declare class DomNode extends DomEventTarget {
  readonly isConnected: boolean;
}
declare class DomText extends DomNode {
  readonly nodeType: 3;
  data: string;
}
declare class DomComment extends DomNode {
  readonly nodeType: 8;
  readonly data: string;
}
declare class DomElement extends DomNode {
  readonly nodeType: 1;
  readonly localName: string;
  readonly namespaceURI: string | null;
  readonly attributes: DomNodeList<DomAttr>;
  readonly childNodes: DomNodeList<DomChild>;
  matches(selectors: string): boolean;
  querySelectorAll(selectors: string): DomNodeList<DomElement>;
  hasAttribute(name: string): boolean;
  removeAttribute(name: string): void;
  replaceChildren(...nodes: Array<DomNode>): void;
  value: string;
  checked: boolean;
  click(): void;
  focus(): void;
  dispatchEvent(event: DomEvent): boolean;
}
type DomChild = DomElement | DomText | DomComment;
declare class DomErrorEvent {
  readonly message: string | void;
  readonly error: unknown;
  readonly target: { readonly src?: string, readonly href?: string, ... };
}
declare class DomDocument {
  readonly body: DomElement;
}
declare class DomParser {
  parseFromString(html: string, type: "text/html"): DomDocument;
}
declare var DOMParser: typeof DomParser;
declare var document: {
  readonly body: DomElement,
  readonly readyState: string,
  createElement(tag: string): DomElement,
  open(): void,
  write(html: string): void,
  close(): void,
  addEventListener(type: "readystatechange", listener: () => void): void,
  ...
};
declare class DomWindow {
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void, capture?: boolean): void;
  addEventListener(type: "load", listener: () => void): void;
  removeEventListener(type: "error", listener: (event: DomErrorEvent) => void, capture?: boolean): void;
  setInterval: (callback: () => void, ms: number) => Timer;
  clearInterval: (timer: Timer) => void;
}
declare var window: DomWindow;

export type Container = DomElement;
export type Node =
  | { readonly kind: "text", readonly text: string }
  | {
      readonly kind: "element",
      readonly tag: string,
      readonly svg: boolean,
      readonly label: number,
      readonly attributes: ReadonlyArray<Readonly<[string, string]>>,
      readonly value: string | null,
      readonly checked: boolean | null,
      readonly clickable: boolean,
      readonly pressable: boolean,
      readonly focusable: boolean,
      readonly typeable: boolean,
      readonly children: ReadonlyArray<Node>,
    };
export type Failure = { readonly message: string, readonly exhausted: boolean };
export type Observation = {
  readonly failure: Failure | null,
  readonly tree: ReadonlyArray<Node>,
  readonly timers: ReadonlyArray<Readonly<[number, number]>>,
  readonly next_due: number | null,
};
type Timer = { readonly callback: () => void, readonly ms: number, due: number, readonly created: number };
*/

const SVG = "http://www.w3.org/2000/svg";
const TOGGLES = "input[type=checkbox], input[type=radio]";
const CLICKABLE = `[data-clickable], [data-clickable] *, ${TOGGLES}`;
const PRESSABLE = "[data-pressable], [data-pressable] *";
const FOCUSABLE = "[data-focusable], [data-focusable] *";

const timers /*: Set<Timer> */ = new Set();
let now = 0;
let created = 0;
let mounted /*: DomElement | null */ = null;
let labels /*: WeakMap<DomElement, number> */ = new WeakMap();
let labelled = 0;

window.setInterval = (callback, ms) => {
  const timer = { callback, ms, due: now + Math.max(ms, 1), created: ++created };
  timers.add(timer);
  return timer;
};
window.clearInterval = (timer) => {
  timers.delete(timer);
};

function elements() /*: Array<DomElement> */ {
  return mounted === null ? [] : [...mounted.querySelectorAll("*")];
}

function find(label /*: number */) /*: DomElement */ {
  const element = elements().find((element) => labels.get(element) === label);
  if (element === undefined) throw new Error(`e${label} is not shown`);
  return element;
}

function failure(run /*: () => void */) /*: Failure | null */ {
  const errors /*: Array<unknown> */ = [];
  const listener = (event /*: DomErrorEvent */) => {
    errors.push(event.error ?? event.message);
  };
  window.addEventListener("error", listener);
  try {
    run();
  } catch (error) {
    errors.push(error);
  }
  window.removeEventListener("error", listener);
  return failureOf(errors);
}

function failureOf(errors /*: ReadonlyArray<unknown> */) /*: Failure | null */ {
  if (errors.length === 0) return null;
  return {
    message: errors.map((error) => (error instanceof Error ? error.stack : null) ?? String(error)).join("\n"),
    exhausted: errors.some((error) => error instanceof RangeError),
  };
}

function tree(parent /*: DomElement */) /*: Array<Node> */ {
  const out /*: Array<Node> */ = [];
  for (const node of parent.childNodes) {
    const last = out.at(-1);
    if (node.nodeType === 3 && node.data === "") continue;
    else if (node.nodeType === 3 && last?.kind === "text") out[out.length - 1] = { kind: "text", text: last.text + node.data };
    else if (node.nodeType === 3) out.push({ kind: "text", text: node.data });
    else if (node.nodeType === 1) {
      const input = node.localName === "input";
      const textarea = node.localName === "textarea";
      out.push({
        kind: "element",
        tag: node.localName,
        svg: node.namespaceURI === SVG,
        label: labels.get(node) ?? 0,
        attributes: [...node.attributes].map(({ name, value }) => [name, value]),
        value: node.matches("input, textarea, select") ? node.value.toWellFormed() : null,
        checked: input ? node.checked : null,
        clickable: node.matches(CLICKABLE),
        pressable: node.matches(PRESSABLE),
        focusable: node.matches(FOCUSABLE),
        typeable: textarea || (input && !node.matches(TOGGLES)),
        children: textarea ? [] : tree(node),
      });
    }
  }
  return out;
}

function observe(failure /*: Failure | null */) /*: Observation */ {
  for (const element of elements()) if (!labels.has(element)) labels.set(element, ++labelled);
  let due /*: number | null */ = null;
  for (const timer of timers) if (due === null || timer.due < due) due = timer.due;
  return {
    failure,
    tree: mounted === null ? [] : tree(mounted),
    timers: [...timers].map((timer) => [timer.ms, timer.due]),
    next_due: due === null ? null : due - now,
  };
}

function reset() /*: void */ {
  timers.clear();
  now = 0;
  created = 0;
  mounted = null;
  labelled = 0;
}

export function mount(run /*: (container: DomElement) => void */) /*: Observation */ {
  reset();
  const container = document.createElement("div");
  document.body.replaceChildren(container);
  mounted = container;
  labels = new WeakMap();
  return observe(failure(() => run(container)));
}

function removeInputDefaults(container /*: DomElement */) /*: void */ {
  for (const input of container.querySelectorAll("input")) {
    if (input.hasAttribute("value")) {
      const value = input.value;
      input.removeAttribute("value");
      input.value = value;
    }
    if (input.hasAttribute("checked")) {
      const checked = input.checked;
      input.removeAttribute("checked");
      input.checked = checked;
    }
  }
}

export function show(html /*: string */) /*: Observation */ {
  reset();
  const body = new DOMParser().parseFromString(html, "text/html").body;
  removeInputDefaults(body);
  mounted = body;
  return observe(null);
}

function descendants(parent /*: DomElement */, out /*: Array<DomChild> */ = []) /*: Array<DomChild> */ {
  for (const node of parent.childNodes) {
    out.push(node);
    if (node.nodeType === 1) descendants(node, out);
  }
  return out;
}

function describeNode(node /*: DomChild */) /*: string */ {
  if (node.nodeType === 1) return `<${node.localName}>`;
  if (node.nodeType === 3) return JSON.stringify(node.data);
  return `<!--${node.data}-->`;
}

export async function open(html /*: string */) /*: Promise<{ readonly observation: Observation, readonly replaced: string | null }> */ {
  reset();
  const errors /*: Array<unknown> */ = [];
  const listener = (event /*: DomErrorEvent */) => {
    const { src, href } = event.target;
    errors.push(event.error ?? event.message ?? `the document failed to load ${src ?? href ?? "a resource"}`);
  };
  document.open();
  window.addEventListener("error", listener, true);
  let served /*: Array<DomChild> */ = [];
  document.addEventListener("readystatechange", () => {
    if (document.readyState === "interactive") served = descendants(document.body);
  });
  const loaded = new Promise/*:: <void> */((resolve) => window.addEventListener("load", () => resolve()));
  document.write(html);
  document.close();
  await loaded;
  window.removeEventListener("error", listener, true);
  mounted = document.body;
  removeInputDefaults(document.body);
  const gone = served.filter((node) => !node.isConnected);
  return {
    observation: observe(failureOf(errors)),
    replaced: gone.length === 0 ? null : `${gone.length} nodes, the first ${describeNode(gone[0])}`,
  };
}

export function takeFocus(label /*: number */) /*: Observation */ {
  const target = find(label);
  return observe(failure(() => target.focus()));
}

export function look() /*: Observation */ {
  return observe(null);
}

export function click(label /*: number */) /*: Observation */ {
  const target = find(label);
  return observe(
    failure(() => {
      if (target.namespaceURI !== SVG) target.click();
      else target.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true }));
    }),
  );
}

export function press(label /*: number */, init /*: KeyInit */) /*: Observation */ {
  const target = find(label);
  return observe(
    failure(() => {
      target.dispatchEvent(new KeyboardEvent("keydown", { ...init, bubbles: true, cancelable: true }));
    }),
  );
}

export function focus(label /*: number */, type /*: "focusin" | "focusout" */) /*: Observation */ {
  const target = find(label);
  return observe(
    failure(() => {
      target.dispatchEvent(new FocusEvent(type, { bubbles: true }));
    }),
  );
}

export function typeInto(label /*: number */, text /*: string */) /*: Observation */ {
  const input = find(label);
  return observe(
    failure(() => {
      if (input.localName !== "input" && input.localName !== "textarea") throw new Error(`<${input.localName}> is not an input`);
      input.value = text;
      input.dispatchEvent(new InputEvent("input", { bubbles: true, inputType: "insertText", data: text }));
    }),
  );
}

export function advance(by /*: number */) /*: Observation */ {
  const until = now + by;
  for (;;) {
    let next /*: Timer | null */ = null;
    for (const timer of timers) {
      if (timer.due > until) continue;
      if (next === null || timer.due < next.due || (timer.due === next.due && timer.created < next.created)) next = timer;
    }
    if (next === null) break;
    const due = next;
    now = due.due;
    due.due = now + Math.max(due.ms, 1);
    const failed = failure(due.callback);
    if (failed !== null) return observe(failed);
  }
  now = until;
  return observe(null);
}
