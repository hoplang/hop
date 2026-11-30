// @flow strict

/*::
declare class DomEvent {}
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
  getElementById(id: string): DomElement | null,
  createElement(tag: string): DomElement,
  ...
};
declare var window: {
  readonly scrollX: number,
  readonly scrollY: number,
  scrollTo(x: number, y: number): void,
  addEventListener(type: "error", listener: (event: DomErrorEvent) => void): void,
  ...
};
*/

/*::
import type { Mounted } from "../../../hop-core/src/ir/flat_to_js/runtime";
type LoadFn = (
  container: DomElement,
  args: unknown,
) => Mounted;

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
type View = {
  readonly style: DomElement,
  readonly errorOverlay: DomElement,
  css: string | null,
  version: string | null,
  container: DomElement,
  mounted: Mounted | null,
};
*/

function main() {
  const ui = elementById(document, "hop-dev").shadowRoot;
  if (!ui) throw new Error("the shell has no #hop-dev with a shadow root");
  const connectionStatus = elementById(ui, "connection-status");
  const eventSourceUrlScript = elementById(document, "event-source-url");

  const eventSourceUrl /*: string */ = JSON.parse(eventSourceUrlScript.textContent);
  const view /*: View */ = {
    style: elementById(document, "hop-css"),
    errorOverlay: elementById(ui, "error-overlay"),
    css: null,
    version: null,
    container: elementById(document, "app"),
    mounted: null,
  };

  window.addEventListener("error", (event) => {
    showError(view, event.error === undefined ? event.message : describe(event.error));
  });

  const source = new EventSource(eventSourceUrl);
  source.onopen = () => connectionStatus.togglePopover(false);
  source.onerror = () => connectionStatus.togglePopover(true);
  source.onmessage = (message) => apply(view, JSON.parse(message.data));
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
    let mounted;
    try {
      mounted = load(page.js)(container, page.args);
    } catch (error) {
      showError(view, describe(error));
      return;
    }
    before = view.mounted;
    const [x, y] = [window.scrollX, window.scrollY];
    view.container.replaceWith(container);
    view.container = container;
    view.mounted = mounted;
    view.version = page.version;
    window.scrollTo(x, y);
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
