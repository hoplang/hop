// @flow strict

/*::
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
declare class DomElement extends DomNode {
  textContent: string;
  readonly shadowRoot: DomShadowRoot | null;
  replaceWith(node: DomNode): void;
  append(...nodes: ReadonlyArray<DomNode>): void;
  setAttribute(name: string, value: string): void;
  togglePopover(force: boolean): boolean;
}
interface DomRoot {
  getElementById(id: string): DomElement | null;
}
declare class DomShadowRoot extends DomNode implements DomRoot {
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
  getElementById(id: string): DomElement | null,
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
declare var location: { reload(): void, ... };
*/

/*::
import type { Page } from "../../../hop-core/src/ir/flat_to_js/runtime/runtime.js";
type PageModule = { readonly mount: (container: DomElement) => Page };

type Snapshot = {
  readonly css: string,
  readonly page:
    | { readonly type: "ready", readonly url: string }
    | { readonly type: "failed", readonly error: string },
};
type View = {
  readonly style: DomElement,
  readonly errorOverlay: DomElement,
  css: string | null,
  url: string | null,
  wanted: string | null,
  container: DomElement,
  mounted: Page | null,
};
*/

function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

function COUNT(name /*: string */) /*: void */ {}

function main() {
  const panicked = registerPanicHandler();
  const host = elementById(document, "hop-dev");
  const ui = host.shadowRoot;
  if (!ui) throw new Error("the shell has no #hop-dev with a shadow root");
  const connectionStatus = elementById(ui, "connection-status");
  const eventSourceUrlScript = elementById(document, "event-source-url");

  const eventSourceUrl /*: string */ = JSON.parse(eventSourceUrlScript.textContent);
  const view /*: View */ = {
    style: elementById(document, "hop-css"),
    errorOverlay: elementById(ui, "error-overlay"),
    css: null,
    url: null,
    wanted: null,
    container: elementById(document, "app"),
    mounted: null,
  };

  const source = new EventSource(eventSourceUrl);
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
    view.style.textContent = snapshot.css;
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
  const container = document.createElement("div");
  container.setAttribute("id", "app");
  const mounted = module.mount(container);
  const before = view.mounted;
  const [x, y] = [window.scrollX, window.scrollY];
  view.container.replaceWith(container);
  view.container = container;
  view.mounted = mounted;
  view.url = url;
  window.scrollTo(x, y);
  view.errorOverlay.togglePopover(false);
  before?.unmount();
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

function elementById(
  root /*: DomRoot */,
  id /*: string */,
) /*: DomElement */ {
  const found = root.getElementById(id);
  if (!found) throw new Error(`the shell has no #${id}`);
  return found;
}

main();
