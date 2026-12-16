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
declare class DomNode extends DomEventTarget {}
declare class DomText extends DomNode {
  readonly nodeType: 3;
  data: string;
}
declare class DomComment extends DomNode {
  readonly nodeType: 8;
}
declare class DomElement extends DomNode {
  readonly nodeType: 1;
  readonly localName: string;
  readonly namespaceURI: string | null;
  readonly attributes: DomNodeList<DomAttr>;
  readonly childNodes: DomNodeList<DomChild>;
  matches(selectors: string): boolean;
  querySelectorAll(selectors: string): DomNodeList<DomElement>;
  replaceChildren(...nodes: Array<DomNode>): void;
  value: string;
  checked: boolean;
  click(): void;
  dispatchEvent(event: DomEvent): boolean;
}
type DomChild = DomElement | DomText | DomComment;
declare class DomErrorEvent {
  readonly message: string;
  readonly error: unknown;
}
declare var document: {
  readonly body: DomElement,
  createElement(tag: string): DomElement,
  ...
};
declare var window: {
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void): void,
  removeEventListener(type: "error", listener: (event: DomErrorEvent) => void): void,
  setInterval: (callback: () => void, ms: number) => Timer,
  clearInterval: (timer: Timer) => void,
  ...
};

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
        value: node.matches("input, textarea, select") ? node.value : null,
        checked: input ? node.checked : null,
        clickable: node.matches(CLICKABLE),
        typeable: textarea || (input && !node.matches(TOGGLES)),
        children: tree(node),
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

export function mount(run /*: (container: DomElement) => void */) /*: Observation */ {
  timers.clear();
  now = 0;
  created = 0;
  mounted = null;
  labelled = 0;
  return replace(run);
}

export function replace(run /*: (container: DomElement) => void */) /*: Observation */ {
  const container = document.createElement("div");
  return load(() => {
    document.body.replaceChildren(container);
    mounted = container;
    run(container);
  });
}

export function load(run /*: () => void */) /*: Observation */ {
  const previous = elements().map((element) => labels.get(element));
  const failed = failure(run);
  labels = new WeakMap();
  elements().forEach((element, index) => {
    const label = previous[index];
    if (label !== undefined) labels.set(element, label);
  });
  return observe(failed);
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

export function typeInto(label /*: number */, text /*: string */) /*: Observation */ {
  const input = find(label);
  return observe(
    failure(() => {
      if (input.localName !== "input" && input.localName !== "textarea") throw new Error(`<${input.localName}> is not an input`);
      input.value = text;
      input.dispatchEvent(new Event("input", { bubbles: true }));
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
