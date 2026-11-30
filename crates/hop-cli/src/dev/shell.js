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

type ModuleChangedEvent = {
  readonly type: "module_changed",
  readonly js: string,
  readonly args: unknown,
};
type CssChangedEvent = {
  readonly type: "css_changed",
  readonly text: string,
};
type ShowErrorEvent = {
  readonly type: "show_error",
  readonly text: string,
};
type ClearErrorEvent = {
  readonly type: "clear_error",
};
type DevServerEvent = ModuleChangedEvent | CssChangedEvent | ShowErrorEvent | ClearErrorEvent;
type PageState = {
  container: DomElement,
  mounted: Mounted | null,
};
*/

function main() {
  const style = elementById(document, "hop-css");
  const container = elementById(document, "app");
  const ui = elementById(document, "hop-dev").shadowRoot;
  if (!ui) throw new Error("the shell has no #hop-dev with a shadow root");
  const errorOverlay = elementById(ui, "error-overlay");
  const connectionStatus = elementById(ui, "connection-status");
  const eventSourceUrlScript = elementById(document, "event-source-url");

  const eventSourceUrl /*: string */ = JSON.parse(eventSourceUrlScript.textContent);
  const pageState /*: PageState */ = { container, mounted: null };

  window.addEventListener("error", (event) => {
    showError(errorOverlay, event.error === undefined ? event.message : describe(event.error));
  });

  const source = new EventSource(eventSourceUrl);
  source.onopen = () => connectionStatus.togglePopover(false);
  source.onerror = () => connectionStatus.togglePopover(true);
  source.onmessage = (message) => {
    const event /*: DevServerEvent */ = JSON.parse(message.data);
    switch (event.type) {
      case "module_changed":
        handleModuleChanged(pageState, errorOverlay, event);
        break;
      case "css_changed":
        style.textContent = event.text;
        break;
      case "show_error":
        showError(errorOverlay, event.text);
        break;
      case "clear_error":
        errorOverlay.togglePopover(false);
        break;
    }
  };
}

function handleModuleChanged(
  pageState /*: PageState */,
  errorOverlay /*: DomElement */,
  event /*: ModuleChangedEvent */,
) {
  const { mounted } = pageState;
  const { js, args } = event;
  const nextContainer = document.createElement("div");
  nextContainer.setAttribute("id", "app");
  let nextMounted;
  try {
    nextMounted = load(js)(nextContainer, args);
  } catch (error) {
    showError(errorOverlay, describe(error));
    return;
  }
  const [x, y] = [window.scrollX, window.scrollY];
  pageState.container.replaceWith(nextContainer);
  mounted?.unmount();
  pageState.container = nextContainer;
  pageState.mounted = nextMounted;
  window.scrollTo(x, y);
  errorOverlay.togglePopover(false);
}

function load(js /*: string */) /*: LoadFn */ {
  // flowlint-next-line unclear-type:off
  return new Function("container", "args", js) /*:: as any */;
}

function showError(errorOverlay /*: DomElement */, text /*: string */) {
  errorOverlay.textContent = text;
  errorOverlay.togglePopover(true);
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
