// @flow strict

/*::
declare class DomNodeList<out T> {
  readonly [index: number]: T;
  [Symbol.iterator](): Iterator<T>;
}
declare class DomAttr {
  readonly name: string;
  readonly value: string;
}
declare class DomEventTarget {
  addEventListener(type: "input", listener: () => void, capture: true): void;
  removeEventListener(type: "input", listener: () => void, capture: true): void;
}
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
  readonly parentElement: DomElement | null;
  getAttribute(name: string): string | null;
  matches(selectors: string): boolean;
  querySelectorAll(selectors: "*"): DomNodeList<DomElement>;
  replaceChildren(...nodes: Array<DomNode>): void;
  value: string;
  checked: boolean;
  click(): void;
  dispatchEvent(event: DomEvent): boolean;
}
type DomChild = DomElement | DomText | DomComment;
type DomMutationRecord =
  | {
      readonly type: "childList",
      readonly target: DomNode,
      readonly previousSibling: DomChild | null,
      readonly nextSibling: DomChild | null,
      readonly addedNodes: DomNodeList<DomChild>,
      readonly removedNodes: DomNodeList<DomChild>,
      ...
    }
  | {
      readonly type: "attributes",
      readonly target: DomElement,
      readonly attributeName: string,
      readonly oldValue: string | null,
      ...
    }
  | {
      readonly type: "characterData",
      readonly target: DomText,
      readonly oldValue: string | null,
      ...
    };
declare class MutationObserver {
  constructor(callback: () => void): void;
  observe(
    target: DomNode,
    options: {
      readonly subtree: boolean,
      readonly characterData: boolean,
      readonly characterDataOldValue: boolean,
      readonly attributes: boolean,
      readonly attributeOldValue: boolean,
      readonly childList: boolean,
    },
  ): void;
  takeRecords(): Array<DomMutationRecord>;
}
declare class DomErrorEvent {
  readonly message: string;
  readonly error: unknown;
}
declare var Node: { readonly ELEMENT_NODE: 1, readonly TEXT_NODE: 3, ... };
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
*/

/*::
type NodeTree = Array<
  | string
  | {
      readonly tag: string,
      readonly svg: boolean,
      readonly attributes: { readonly [name: string]: string },
      readonly value: string | null,
      readonly checked: boolean | null,
      readonly children: NodeTree,
    },
>;
type Root = { load(program: unknown): void };
type Step =
  | { readonly kind: 0, readonly site: number }
  | { readonly kind: 1, readonly site: number, readonly arm: number }
  | {
      readonly kind: 2,
      readonly site: number,
      readonly key: string | number,
      readonly occurrence: number,
    }
  | { readonly kind: 3, readonly site: number, readonly lambda: number };
type Scope = {
  readonly step: Step | null,
  readonly subScopes: Set<Scope>,
  readonly cells: ReadonlyArray<{ readonly site: number, ... }>,
  ...
};
type Timer = { readonly callback: () => void, readonly ms: number };
type Page = {
  readonly container: DomElement,
  readonly root: Root,
  readonly observer: MutationObserver,
  readonly labels: WeakMap<DomElement, number>,
};
*/

function nodeTree(
  parent /*: DomElement */,
  textInputs /*: ReadonlySet<DomElement> */,
  checkboxes /*: ReadonlySet<DomElement> */,
) /*: NodeTree */ {
  const out /*: NodeTree */ = [];
  for (const node of parent.childNodes) {
    if (node.nodeType === Node.TEXT_NODE && node.data !== "") {
      const last = out.at(-1);
      if (typeof last === "string") out[out.length - 1] = last + node.data;
      else out.push(node.data);
    } else if (node.nodeType === Node.ELEMENT_NODE) {
      const attributes = [...node.attributes].map(({ name, value }) => [name, value]);
      out.push({
        tag: node.localName,
        svg: node.namespaceURI === "http://www.w3.org/2000/svg",
        attributes: Object.fromEntries(attributes),
        value: textInputs.has(node) ? node.value : null,
        checked: checkboxes.has(node) ? node.checked : null,
        children: nodeTree(node, textInputs, checkboxes),
      });
    }
  }
  return out;
}

function checkEvent(records /*: ReadonlyArray<DomMutationRecord> */) {
  const written /*: Map<DomNode, Set<string>> */ = new Map();
  const removed /*: Map<DomChild, Readonly<[DomNode, DomChild | null, DomChild | null]>> */ =
    new Map();
  for (const record of records) {
    const { target } = record;
    if (record.type === "childList") {
      const place = [target, record.previousSibling, record.nextSibling];
      for (const node of record.removedNodes) removed.set(node, place);
      for (const node of record.addedNodes) {
        const what =
          node.nodeType === Node.ELEMENT_NODE
            ? `<${node.localName}>`
            : node.nodeType === Node.TEXT_NODE
              ? `the text ${JSON.stringify(node.data)}`
              : "a marker";
        const from = removed.get(node);
        if (from?.every((part, index) => part === place[index])) {
          throw new Error(`an event moves ${what} back where it was`);
        }
      }
      continue;
    }
    const name = record.type === "attributes" ? record.attributeName : "#text";
    const what =
      record.type === "attributes"
        ? `the attribute ${name} of <${record.target.localName}>`
        : `the text ${JSON.stringify(record.target.data)}`;
    const names = written.get(target) ?? new Set();
    if (names.has(name)) throw new Error(`an event writes ${what} twice`);
    const value =
      record.type === "attributes" ? record.target.getAttribute(name) : record.target.data;
    if (record.oldValue === value) throw new Error(`an event writes ${what} unchanged`);
    names.add(name);
    written.set(target, names);
  }
}

let page /*: Page | null */ = null;
let rootScope /*: Scope | null */ = null;
const timers /*: Set<Timer> */ = new Set();
let started /*: WeakMap<Scope, Map<number, Timer>> */ = new WeakMap();

window.setInterval = (callback, ms) => {
  const timer = { callback, ms };
  timers.add(timer);
  return timer;
};
window.clearInterval = (timer) => {
  timers.delete(timer);
};

function declaredIntervals() /*: Array<Readonly<[ReadonlyArray<Step | null>, number, Timer]>> */ {
  if (!rootScope) throw new Error("no root scope is made");
  const intervals /*: Array<Readonly<[ReadonlyArray<Step | null>, number, Timer]>> */ = [];
  const walk = (scope /*: Scope */, path /*: ReadonlyArray<Step | null> */) => {
    for (const [site, timer] of started.get(scope) ?? []) intervals.push([path, site, timer]);
    for (const child of scope.subScopes) walk(child, [...path, child.step]);
  };
  walk(rootScope, []);
  return intervals;
}

const harness = {
  mount(
    runtime /*: {
      readonly createRoot: (container: DomElement) => Root,
      readonly program: (args: {}, entry: (scope: empty, args: {}) => unknown) => unknown,
      readonly installHotReload: (hooks: unknown) => void,
      ...
    } */,
    body /*: (scope: empty, args: {}) => unknown */,
  ) {
    const container = document.createElement("div");
    document.body.replaceChildren(container);
    timers.clear();
    started = new WeakMap();
    runtime.installHotReload(null);
    const root = runtime.createRoot(container);
    root.load(runtime.program({}, body));
    const observer = new MutationObserver(() => {});
    observer.observe(container, {
      subtree: true,
      characterData: true,
      characterDataOldValue: true,
      attributes: true,
      attributeOldValue: true,
      childList: true,
    });
    page = { container, root, observer, labels: new WeakMap() };
  },

  load(
    runtime /*: {
      readonly program: (args: {}, entry: (scope: empty, args: {}) => unknown) => unknown,
      readonly installHotReload: (hooks: unknown) => void,
      ...
    } */,
    body /*: (scope: empty, args: {}) => unknown */,
    hotReload /*: unknown */,
  ) {
    if (!page) throw new Error("no page is mounted");
    const { container, root, observer } = page;
    runtime.installHotReload(hotReload);
    root.load(runtime.program({}, body));
    observer.takeRecords();
    page = { container, root, observer, labels: new WeakMap() };
  },

  elementIsDisabled(index /*: number */) /*: boolean */ {
    if (!page) throw new Error("no page is mounted");
    const { container } = page;
    let node /*: DomElement | null */ = container.querySelectorAll("*")[index];
    for (; node && node !== container; node = node.parentElement) {
      if (node.matches(":disabled")) return true;
    }
    return false;
  },

  click(index /*: number */) {
    if (!page) throw new Error("no page is mounted");
    const { container, observer } = page;
    const errors /*: Array<string> */ = [];
    const listener = (event /*: DomErrorEvent */) => {
      errors.push((event.error instanceof Error ? event.error.stack : null) ?? event.message);
    };
    window.addEventListener("error", listener);
    const split = () => checkEvent(observer.takeRecords());
    container.addEventListener("input", split, true);
    const target = container.querySelectorAll("*")[index];
    if (target.namespaceURI !== "http://www.w3.org/2000/svg") target.click();
    else target.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true }));
    container.removeEventListener("input", split, true);
    window.removeEventListener("error", listener);
    if (errors.length > 0) throw new Error(errors.join("\n"));
    checkEvent(observer.takeRecords());
  },

  typeInto(index /*: number */, text /*: string */) {
    if (!page) throw new Error("no page is mounted");
    const { container, observer } = page;
    const errors /*: Array<string> */ = [];
    const listener = (event /*: DomErrorEvent */) => {
      errors.push((event.error instanceof Error ? event.error.stack : null) ?? event.message);
    };
    window.addEventListener("error", listener);
    const input = container.querySelectorAll("*")[index];
    if (input.localName !== "input") throw new Error(`<${input.localName}> is not an input`);
    input.value = text;
    input.dispatchEvent(new Event("input", { bubbles: true }));
    window.removeEventListener("error", listener);
    if (errors.length > 0) throw new Error(errors.join("\n"));
    checkEvent(observer.takeRecords());
  },

  tick(index /*: number */) {
    if (!page) throw new Error("no page is mounted");
    const { observer } = page;
    const timer = declaredIntervals()[index][2];
    if (!timers.has(timer)) throw new Error("the interval has no live timer");
    timer.callback();
    checkEvent(observer.takeRecords());
  },

  intervals() /*: string */ {
    const intervals = declaredIntervals().map(([path, site, timer]) => [
      path,
      site,
      timers.has(timer) ? timer.ms : null,
    ]);
    return JSON.stringify([intervals, timers.size]);
  },

  interval(scope /*: Scope */, site /*: number */, timer /*: Timer */) {
    const timers = started.get(scope) ?? new Map();
    timers.set(site, timer);
    started.set(scope, timers);
  },

  rootScope(scope /*: Scope */) {
    rootScope = scope;
  },

  cellPaths() /*: string */ {
    if (!rootScope) throw new Error("no root scope is made");
    const cells /*: Array<Readonly<[ReadonlyArray<Step | null>, number]>> */ = [];
    const walk = (scope /*: Scope */, path /*: ReadonlyArray<Step | null> */) => {
      for (const cell of scope.cells) cells.push([path, cell.site]);
      for (const child of scope.subScopes) walk(child, [...path, child.step]);
    };
    walk(rootScope, []);
    return JSON.stringify(cells);
  },

  serializeDom(
    newLabels /*: ReadonlyArray<number> */,
    textInputs /*: ReadonlyArray<boolean> */,
    checkboxes /*: ReadonlyArray<boolean> */,
  ) /*: string */ {
    if (!page) throw new Error("no page is mounted");
    const { container, labels } = page;
    const elements = [...container.querySelectorAll("*")];
    const before = elements.map((element) => labels.get(element) ?? null);
    elements.forEach((element, index) => labels.set(element, newLabels[index]));
    const fields = new Set(elements.filter((_, index) => textInputs[index]));
    const boxes = new Set(elements.filter((_, index) => checkboxes[index]));
    return JSON.stringify([nodeTree(container, fields, boxes), before]);
  },
};
