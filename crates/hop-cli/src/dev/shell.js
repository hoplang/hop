// @flow strict

/*::
declare class DomEvent {
  readonly target: unknown;
}
declare class DomErrorEvent extends DomEvent {
  readonly message: string;
  readonly error: unknown;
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
  addEventListener(type: "click", listener: (event: DomEvent) => void): void,
  ...
};
declare var console: { log(...data: ReadonlyArray<unknown>): void, ... };
declare var window: {
  hop: { scopes(): void },
  readonly scrollX: number,
  readonly scrollY: number,
  scrollTo(x: number, y: number): void,
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void): void,
  ...
};
*/

/*::
import type { Page } from "../../../hop-core/src/session/page";
import type { Scope } from "../../../hop-core/src/ir/flat_to_js/runtime";
type LoadFn = (
  container: DomElement,
  args: unknown,
) => Page;

type Snapshot = {
  readonly css: string,
  readonly page:
    | {
        readonly type: "ready",
        readonly version: string,
        readonly js: string,
        readonly args: unknown,
      }
    | { readonly type: "failed", readonly error: string },
};
type ScopeJson = {
  readonly step: string,
  readonly cells: { readonly [site: string]: unknown },
  readonly elements: { readonly [site: string]: string },
  readonly computations: number,
  readonly children: ReadonlyArray<ScopeJson>,
};
type View = {
  readonly style: DomElement,
  readonly errorOverlay: DomElement,
  readonly scopesPanel: DomElement,
  css: string | null,
  version: string | null,
  container: DomElement,
  mounted: Page | null,
};
*/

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
    scopesPanel: elementById(ui, "scopes-panel"),
    css: null,
    version: null,
    container: elementById(document, "app"),
    mounted: null,
  };
  window.hop = {
    scopes() {
      console.log(scopesText(view.mounted));
    },
  };
  document.addEventListener("click", (event) => {
    if (event.target !== host) view.scopesPanel.textContent = scopesText(view.mounted);
  });

  const source = new EventSource(eventSourceUrl);
  source.onopen = () => connectionStatus.togglePopover(false);
  source.onerror = () => connectionStatus.togglePopover(true);
  source.onmessage = (message) => {
    if (!panicked()) apply(view, JSON.parse(message.data));
  };
}

function registerPanicHandler() /*: () => boolean */ {
  let panicked = false;
  window.addEventListener("error", (event) => {
    if (panicked) return;
    panicked = true;
    const error = event.error === undefined ? event.message : describe(event.error);
    const pre = document.createElement("pre");
    pre.setAttribute("style", "white-space: pre-wrap; font: 13px/1.5 ui-monospace, monospace");
    pre.textContent = `hop dev stopped: the page threw. Reload to start over.\n\n${error}`;
    const body = document.createElement("body");
    body.append(pre);
    const html = document.createElement("html");
    html.append(body);
    document.documentElement.replaceWith(html);
  });
  return () => panicked;
}

function apply(view /*: View */, snapshot /*: Snapshot */) {
  if (snapshot.css !== view.css) {
    view.style.textContent = snapshot.css;
    view.css = snapshot.css;
  }
  const { page } = snapshot;
  if (page.type === "failed") {
    showError(view, page.error);
    return;
  }
  let before = null;
  if (page.version !== view.version) {
    const container = document.createElement("div");
    container.setAttribute("id", "app");
    const mounted = load(page.js)(container, page.args);
    before = view.mounted;
    const [x, y] = [window.scrollX, window.scrollY];
    view.container.replaceWith(container);
    view.container = container;
    view.mounted = mounted;
    view.version = page.version;
    window.scrollTo(x, y);
    view.scopesPanel.textContent = scopesText(mounted);
  }
  view.errorOverlay.togglePopover(false);
  before?.unmount();
}

function load(js /*: string */) /*: LoadFn */ {
  // flowlint-next-line unclear-type:off
  return new Function("container", "args", js) /*:: as any */;
}

function showError(view /*: View */, text /*: string */) {
  view.errorOverlay.textContent = text;
  view.errorOverlay.togglePopover(true);
}

function scopesText(page /*: Page | null */) /*: string */ {
  if (!page) return "no page is mounted";
  const { head, body } = page.roots;
  return JSON.stringify({ head: head ? scopeJson(head) : null, body: scopeJson(body) }, null, 2);
}

function scopeJson(scope /*: Scope */) /*: ScopeJson */ {
  return {
    step: scope.step,
    cells: Object.fromEntries([...scope.cells].map(([site, cell]) => [site, cell.value])),
    elements: Object.fromEntries([...scope.elements].map(([site, element]) => [site, element.localName])),
    computations: scope.nodes.length,
    children: [...scope.children.values()].map(scopeJson),
  };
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
