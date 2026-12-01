// @flow strict

/*::
declare class DomNodeList<out T> {
  readonly [index: number]: T;
  @@iterator(): Iterator<T>;
}
declare class DomAttr {
  readonly name: string;
  readonly value: string;
}
declare class DomEventTarget {}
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
  readonly attributes: DomNodeList<DomAttr>;
  readonly childNodes: DomNodeList<DomChild>;
  readonly parentElement: DomElement | null;
  getAttribute(name: string): string | null;
  matches(selectors: string): boolean;
  querySelectorAll(selectors: "*"): DomNodeList<DomElement>;
  replaceChildren(...nodes: Array<DomNode>): void;
  click(): void;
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
  ...
};
*/

/*::
import type { Scope } from "../flat_to_js/runtime";
type NodeTree = Array<
  | string
  | {
      readonly tag: string,
      readonly attributes: { readonly [name: string]: string },
      readonly children: NodeTree,
    },
>;
type Page = {
  readonly container: DomElement,
  readonly root: Scope,
  readonly observer: MutationObserver,
  readonly labels: WeakMap<DomElement, number>,
};
*/

function nodeTree(parent /*: DomElement */) /*: NodeTree */ {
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
        attributes: Object.fromEntries(attributes),
        children: nodeTree(node),
      });
    }
  }
  return out;
}

function checkClick(records /*: ReadonlyArray<DomMutationRecord> */) {
  const written /*: Map<DomNode, Set<string>> */ = new Map();
  const removed /*: Map<DomChild, Readonly<[DomNode, DomChild | null, DomChild | null]>> */ =
    new Map();
  const inserted /*: Set<DomChild> */ = new Set();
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
        if (inserted.has(node)) throw new Error(`a click inserts ${what} twice`);
        const from = removed.get(node);
        if (from?.every((part, index) => part === place[index])) {
          throw new Error(`a click moves ${what} back where it was`);
        }
        inserted.add(node);
      }
      continue;
    }
    const name = record.type === "attributes" ? record.attributeName : "#text";
    const what =
      record.type === "attributes"
        ? `the attribute ${name} of <${record.target.localName}>`
        : `the text ${JSON.stringify(record.target.data)}`;
    const names = written.get(target) ?? new Set();
    if (names.has(name)) throw new Error(`a click writes ${what} twice`);
    const value =
      record.type === "attributes" ? record.target.getAttribute(name) : record.target.data;
    if (record.oldValue === value) throw new Error(`a click writes ${what} unchanged`);
    names.add(name);
    written.set(target, names);
  }
}

let page /*: Page | null */ = null;

const harness = {
  mount(
    mount /*: (container: DomElement, entry: () => unknown) => { readonly root: Scope, ... } */,
    body /*: (args: {}) => unknown */,
  ) {
    const container = document.createElement("div");
    document.body.replaceChildren(container);
    const { root } = mount(container, () => body({}));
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

  checkScopes(
    cells /*: ReadonlyArray<Readonly<[ReadonlyArray<string>, number]>> */,
    elements /*: ReadonlyArray<Readonly<[ReadonlyArray<string>, number]>> */,
  ) {
    if (!page) throw new Error("no page is mounted");
    const { container, root } = page;
    const shown /*: Set<string> */ = new Set();
    const bound /*: Map<unknown, string> */ = new Map();
    const walk = (scope /*: Scope */, path /*: ReadonlyArray<string> */) /*: void */ => {
      for (const site of scope.cells.keys()) shown.add(JSON.stringify([path, site]));
      for (const [site, node] of scope.elements) bound.set(node, JSON.stringify([path, site]));
      const where = JSON.stringify(path);
      for (const node of scope.nodes) {
        if (node.disposed) throw new Error(`the live scope ${where} has a disposed computation`);
        for (const observer of node.observers) {
          if (observer.disposed) throw new Error(`a disposed computation observes one in ${where}`);
        }
        for (const source /*: unknown */ of node.sources) {
          if (typeof source === "object" && source !== null && source.disposed === true) {
            throw new Error(`a computation in ${where} reads a disposed one`);
          }
        }
      }
      for (const [step, child] of scope.children) walk(child, [...path, step]);
    };
    walk(root, []);
    const kept = new Set(cells.map(([path, site]) => JSON.stringify([path, site])));
    for (const key of kept) {
      if (!shown.has(key)) throw new Error(`the page has no cell ${key}, which the runtime has`);
    }
    for (const key of shown) {
      if (!kept.has(key)) throw new Error(`the page has a cell ${key}, which the runtime has not`);
    }
    const keys = [...container.querySelectorAll("*")].map(
      (node) => bound.get(node) ?? "an element no scope binds",
    );
    const expected = elements.map(([path, site]) => JSON.stringify([path, site]));
    for (let index = 0; index < Math.max(keys.length, expected.length); index++) {
      const [got, want] = [keys[index] ?? "none", expected[index] ?? "none"];
      if (got !== want) {
        throw new Error(`the element ${index} is ${got} on the page and ${want} in the runtime`);
      }
    }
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
    container.querySelectorAll("*")[index].click();
    window.removeEventListener("error", listener);
    if (errors.length > 0) throw new Error(errors.join("\n"));
    checkClick(observer.takeRecords());
  },

  serializeDom(newLabels /*: ReadonlyArray<number> */) /*: string */ {
    if (!page) throw new Error("no page is mounted");
    const { container, labels } = page;
    const elements = [...container.querySelectorAll("*")];
    const before = elements.map((element) => labels.get(element) ?? null);
    elements.forEach((element, index) => labels.set(element, newLabels[index]));
    return JSON.stringify([nodeTree(container), before]);
  },
};
