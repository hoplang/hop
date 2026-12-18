// @flow strict

/*::
import typeof * as Page from "./page.js";
import type { Container, KeyInit, Observation } from "./page.js";

declare class Frame {
  readonly contentWindow: { eval<T>(source: string): T, ... };
  remove(): void;
}
declare var document: {
  readonly body: { append(frame: Frame): void, ... },
  createElement(tag: "iframe"): Frame,
  ...
};

type Reference = { mount(container: Container, entry: unknown, args: {...}): unknown, ... };
type Pages = { readonly live: Page, readonly reference: Page };
type Loaded = {
  readonly server: Observation,
  readonly live: Observation,
  readonly reference: Observation,
  readonly replaced: string | null,
};
type Observed = { readonly live: Observation, readonly reference: Observation };
*/

let frames /*: ReadonlyArray<Frame> */ = [];
let pages /*: Pages | null */ = null;

function current() /*: Pages */ {
  if (pages === null) throw new Error("no page is loaded");
  return pages;
}

function both(act /*: (page: Page) => Observation */) /*: Observed */ {
  const { live, reference } = current();
  return { live: act(live), reference: act(reference) };
}

const island = {
  async load(
    html /*: string */,
    referenceProgram /*: string */,
    args /*: {...} */,
  ) /*: Promise<Loaded> */ {
    for (const frame of frames) frame.remove();
    pages = null;
    const make = () => {
      const frame = document.createElement("iframe");
      document.body.append(frame);
      return frame;
    };
    const live = make();
    const reference = make();
    frames = [live, reference];
    const imports = (paths /*: ReadonlyArray<string> */) =>
      `Promise.all([${paths.map((path) => `import(${JSON.stringify(`/${path}`)})`).join(", ")}])`;
    const [[livePage], [referencePage, referenceModule, program]] = await Promise.all([
      live.contentWindow.eval/*:: <Promise<[Page]>> */(imports(["page.js"])),
      reference.contentWindow.eval/*:: <Promise<[Page, Reference, { readonly entry: unknown, ... }]>> */(
        imports(["page.js", "reference.js", referenceProgram]),
      ),
    ]);
    pages = { live: livePage, reference: referencePage };
    const server = livePage.show(html);
    const mounted = referencePage.mount((container) => {
      referenceModule.mount(container, program.entry, args);
    });
    const { observation, replaced } = await livePage.open(html);
    return { server, live: observation, reference: mounted, replaced };
  },

  click(label /*: number */) /*: Observed */ {
    return both((page) => page.click(label));
  },

  press(label /*: number */, init /*: KeyInit */) /*: Observed */ {
    return both((page) => page.press(label, init));
  },

  takeFocus(label /*: number */) /*: Observed */ {
    const { live, reference } = current();
    return { live: live.takeFocus(label), reference: reference.look() };
  },

  focus(label /*: number */, type /*: "focusin" | "focusout" */) /*: Observed */ {
    return both((page) => page.focus(label, type));
  },

  typeInto(label /*: number */, text /*: string */) /*: Observed */ {
    return both((page) => page.typeInto(label, text));
  },

  advance(by /*: number */) /*: Observed */ {
    return both((page) => page.advance(by));
  },
};
