// @flow strict

import { createRoot, installHotReload } from "/hop/runtime.js";
import { HotReload } from "/hop/hot_reload.js";

/*::
import type { DomElement as RuntimeElement, Program, Root } from "/hop/runtime.js";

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
declare class DomMessageEvent extends DomEvent {
  readonly data: string;
}
declare class DomNode {}
declare class DomElement extends RuntimeElement {
  id: string;
  attachShadow(init: { readonly mode: "open" }): DomShadowRoot;
  replaceWith(node: DomElement): void;
  append(...nodes: ReadonlyArray<DomElement>): void;
  togglePopover(force: boolean): boolean;
}
declare class DomShadowRoot extends DomNode {
  innerHTML: string;
  getElementById(id: string): DomElement | null;
}
declare class EventSource {
  constructor(url: string): void;
  onmessage: ((event: DomMessageEvent) => void) | null;
  onopen: ((event: DomEvent) => void) | null;
  onerror: ((event: DomEvent) => void) | null;
}
declare var document: {
  readonly documentElement: DomElement,
  readonly head: DomElement,
  readonly body: DomElement,
  createElement(tag: string): DomElement,
  ...
};
declare class DomWindow {
  readonly scrollX: number;
  readonly scrollY: number;
  scrollTo(x: number, y: number): void;
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void): void;
  addEventListener(type: "unhandledrejection", listener: (event: DomPromiseRejectionEvent) => void): void;
}
declare var window: DomWindow;
declare var location: { readonly pathname: string, readonly search: string, reload(): void, ... };
declare class URLSearchParams {
  constructor(search: string): void;
  get(name: string): string | null;
}
declare function encodeURIComponent(part: string): string;
*/

/*::
type PageModule = { readonly page: { readonly head: Program, readonly body: Program } };

type Snapshot = {
  readonly css: string,
  readonly page:
    | { readonly type: "ready", readonly url: string }
    | { readonly type: "failed", readonly error: string },
};
type View = {
  readonly stylesheet: DomElement,
  readonly errorOverlay: DomElement,
  readonly head: Root,
  readonly body: Root,
  css: string | null,
  url: string | null,
  wanted: string | null,
};
*/

function main() {
  installHotReload(new HotReload());
  const panicked = registerPanicHandler();
  const stylesheet = document.createElement("link");
  stylesheet.setAttribute("rel", "stylesheet");
  document.head.append(stylesheet);
  const app = document.createElement("div");
  document.body.append(app);
  const { errorOverlay, connectionStatus } = attachDevOverlay();

  const view /*: View */ = {
    stylesheet,
    errorOverlay,
    head: createRoot(document.head),
    body: createRoot(app),
    css: null,
    url: null,
    wanted: null,
  };

  const source = new EventSource(eventSourceUrl());
  let opened = false;
  source.onopen = () => {
    if (opened) location.reload();
    opened = true;
    connectionStatus.togglePopover(false);
  };
  source.onerror = () => connectionStatus.togglePopover(true);
  source.onmessage = (message) => {
    if (!panicked()) apply(view, JSON.parse(message.data));
  };
}

function attachDevOverlay() /*: { readonly errorOverlay: DomElement, readonly connectionStatus: DomElement } */ {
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
  return { errorOverlay, connectionStatus };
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

function apply(view /*: View */, snapshot /*: Snapshot */) {
  if (snapshot.css !== view.css) {
    view.stylesheet.setAttribute("href", snapshot.css);
    view.css = snapshot.css;
  }
  const { page } = snapshot;
  if (page.type === "failed") {
    view.wanted = null;
    showError(view, page.error);
    return;
  }
  const { url } = page;
  view.wanted = url;
  if (url === view.url) {
    view.errorOverlay.togglePopover(false);
    return;
  }
  load(url).then(
    (module) => {
      if (view.wanted === url && view.url !== url) replacePage(view, url, module);
    },
    (error) => {
      if (view.wanted === url) showError(view, describe(error));
    },
  );
}

function replacePage(view /*: View */, url /*: string */, module /*: PageModule */) {
  const [x, y] = [window.scrollX, window.scrollY];
  view.head.load(module.page.head);
  view.body.load(module.page.body);
  view.url = url;
  window.scrollTo(x, y);
  view.errorOverlay.togglePopover(false);
}

function load(url /*: string */) /*: Promise<PageModule> */ {
  // $FlowFixMe[unsupported-syntax]
  return import(url);
}

function showError(view /*: View */, text /*: string */) {
  view.errorOverlay.textContent = text;
  view.errorOverlay.togglePopover(true);
}

function describe(error /*: unknown */) /*: string */ {
  if (error instanceof Error) return error.stack ?? error.message;
  return String(error);
}

function eventSourceUrl() /*: string */ {
  const seed = new URLSearchParams(location.search).get("seed") ?? "0";
  const page = location.pathname.slice(1);
  return `/events?page=${encodeURIComponent(page)}&seed=${seed}`;
}

main();
