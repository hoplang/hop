// @flow strict

import { start } from "/hop/runtime.js";

/*::
import type { DomElement as RuntimeElement, Island } from "/hop/runtime.js";

declare class DomEvent {
  readonly target: unknown;
}
declare class DomErrorEvent extends DomEvent {
  readonly message: string;
  readonly error: unknown;
}
declare class DomPromiseRejectionEvent extends DomEvent {
  readonly reason: unknown;
}
declare class DomNode {
  isEqualNode(other: DomNode | DomElement): boolean;
}
declare class DomElement extends RuntimeElement {
  id: string;
  readonly childNodes: Iterable<DomNode>;
  attachShadow(init: { readonly mode: "open" }): DomShadowRoot;
  replaceWith(node: DomElement): void;
  replaceChildren(...nodes: ReadonlyArray<DomNode>): void;
  append(...nodes: ReadonlyArray<DomElement>): void;
  togglePopover(force: boolean): boolean;
  getAttribute(name: string): string | null;
}
declare class DomShadowRoot extends DomNode {
  innerHTML: string;
  getElementById(id: string): DomElement | null;
}
declare class DomDocument {
  readonly documentElement: DomElement;
  readonly head: DomElement;
  readonly body: DomElement;
  createElement(tag: string): DomElement;
  querySelector(selector: string): DomElement | null;
  querySelectorAll(selector: string): Iterable<DomElement>;
  importNode(node: DomElement, deep: true): DomElement;
}
declare class DOMParser {
  parseFromString(text: string, type: "text/html"): DomDocument;
}
declare class Response {
  text(): Promise<string>;
}
declare function fetch(url: string): Promise<Response>;
declare class EventSource {
  constructor(url: string): void;
  onmessage: ((event: DomEvent) => void) | null;
  onopen: ((event: DomEvent) => void) | null;
  onerror: ((event: DomEvent) => void) | null;
}
declare var document: DomDocument;
declare class DomWindow {
  readonly scrollX: number;
  readonly scrollY: number;
  scrollTo(x: number, y: number): void;
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void): void;
  addEventListener(type: "unhandledrejection", listener: (event: DomPromiseRejectionEvent) => void): void;
}
declare var window: DomWindow;
declare var location: { readonly href: string, ... };
*/

/*::
type IslandModule = { readonly islands: { readonly [key: string]: Island } };
type View = {
  readonly host: DomElement,
  readonly errorOverlay: DomElement,
  version: string | null,
  islands: { dispose(): void },
};
*/

function main() {
  const panicked = registerPanicHandler();
  const { host, errorOverlay, connectionStatus } = attachDevOverlay();
  const view /*: View */ = {
    host,
    errorOverlay,
    version: versionOf(document),
    islands: { dispose() {} },
  };
  let queue = importIslands(document).then((module) => {
    const error = errorOf(document);
    if (error !== null) showError(view, error);
    if (module !== null) view.islands = start(module.islands);
  });
  const update = () => {
    queue = queue.then(() => (panicked() ? undefined : refresh(view)));
  };

  const source = new EventSource("/events");
  let opened = false;
  source.onopen = () => {
    if (opened) update();
    opened = true;
    connectionStatus.togglePopover(false);
  };
  source.onerror = () => connectionStatus.togglePopover(true);
  source.onmessage = update;
}

async function refresh(view /*: View */) /*: Promise<void> */ {
  let next;
  let module;
  try {
    const response = await fetch(location.href);
    next = new DOMParser().parseFromString(await response.text(), "text/html");
    const error = errorOf(next);
    if (error !== null) {
      showError(view, error);
      return;
    }
    if (versionOf(next) === view.version) {
      view.errorOverlay.togglePopover(false);
      return;
    }
    module = await importIslands(next);
    await loadStylesheets(next);
  } catch (error) {
    showError(view, describe(error));
    return;
  }
  const [x, y] = [window.scrollX, window.scrollY];
  view.islands.dispose();
  view.islands = { dispose() {} };
  const kept = [...document.head.childNodes];
  document.head.replaceChildren(
    ...[...next.head.childNodes].map((node) => {
      const index = kept.findIndex((old) => old.isEqualNode(node));
      return index === -1 ? node : kept.splice(index, 1)[0];
    }),
  );
  next.body.append(view.host);
  document.body.replaceWith(next.body);
  view.version = versionOf(next);
  view.errorOverlay.togglePopover(false);
  if (module !== null) view.islands = start(module.islands);
  window.scrollTo(x, y);
}

function loadStylesheets(next /*: DomDocument */) /*: Promise<unknown> */ {
  const current = [...document.head.childNodes];
  const added = [...next.querySelectorAll("link[rel=stylesheet]")].filter(
    (link) => !current.some((old) => old.isEqualNode(link)),
  );
  return Promise.all(
    added.map((link) => {
      const loading = document.importNode(link, true);
      return new Promise((resolve) => {
        loading.addEventListener("load", () => resolve());
        loading.addEventListener("error", () => resolve());
        document.head.append(loading);
      });
    }),
  );
}

function importIslands(page /*: DomDocument */) /*: Promise<IslandModule | null> */ {
  const href = page.querySelector("link[data-hop-islands]")?.getAttribute("href") ?? null;
  // $FlowFixMe[unsupported-syntax]
  return href === null ? Promise.resolve(null) : import(href);
}

function versionOf(page /*: DomDocument */) /*: string | null */ {
  return page.querySelector("meta[name=hop-version]")?.getAttribute("content") ?? null;
}

function errorOf(page /*: DomDocument */) /*: string | null */ {
  const element = page.querySelector("#hop-error");
  return element === null ? null : JSON.parse(element.textContent);
}

function attachDevOverlay() /*: { readonly host: DomElement, readonly errorOverlay: DomElement, readonly connectionStatus: DomElement } */ {
  const host = document.createElement("hop-dev");
  host.id = "hop-dev";
  const ui = host.attachShadow({ mode: "open" });
  ui.innerHTML = `
    <style>
      :host {
        all: initial !important;
      }
      [popover] {
        margin: 0;
        border: 0;
        box-sizing: border-box;
      }
      #error-overlay {
        inset: 0;
        width: auto;
        height: auto;
        padding: 16px;
        overflow: auto;
        background: rgb(24 24 24 / 0.94);
        color: #f4f4f4;
        white-space: pre-wrap;
        font: 13px/1.5 ui-monospace, monospace;
      }
      #connection-status {
        inset: auto 8px 8px auto;
        padding: 4px 8px;
        border-radius: 4px;
        background: #b00020;
        color: #fff;
        font: 12px sans-serif;
      }
    </style>
    <pre id="error-overlay" popover="manual"></pre>
    <div id="connection-status" popover="manual">hop dev: disconnected</div>
  `;
  const errorOverlay = ui.getElementById("error-overlay");
  const connectionStatus = ui.getElementById("connection-status");
  if (!errorOverlay || !connectionStatus) throw new Error("the dev overlay is missing an element");
  document.body.append(host);
  return { host, errorOverlay, connectionStatus };
}

function registerPanicHandler() /*: () => boolean */ {
  let panicked = false;
  const panic = (error /*: string */) => {
    if (panicked) return;
    panicked = true;
    const pre = document.createElement("pre");
    pre.setAttribute("style", "white-space: pre-wrap; font: 13px/1.5 ui-monospace, monospace");
    pre.textContent = `hop dev stopped: the page threw. Reload to start over.\n\n${error}`;
    const body = document.createElement("body");
    body.append(pre);
    const html = document.createElement("html");
    html.append(body);
    document.documentElement.replaceWith(html);
  };
  window.addEventListener("error", (event) => {
    panic(event.error === undefined ? event.message : describe(event.error));
  });
  window.addEventListener("unhandledrejection", (event) => panic(describe(event.reason)));
  return () => panicked;
}

function showError(view /*: View */, text /*: string */) {
  view.errorOverlay.textContent = text;
  view.errorOverlay.togglePopover(true);
}

function describe(error /*: unknown */) /*: string */ {
  if (error instanceof Error) return error.stack ?? error.message;
  return String(error);
}

main();
