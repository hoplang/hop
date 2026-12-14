// @flow strict

/*::
import typeof * as Page from "./page.js";
import type { Container, Observation } from "./page.js";

declare class Frame {
  readonly contentWindow: { eval<T>(source: string): T, ... };
  remove(): void;
}
declare var document: {
  readonly body: { append(frame: Frame): void, ... },
  createElement(tag: "iframe"): Frame,
  ...
};

type Root = { load(program: unknown): void };
type Runtime = {
  createRoot(container: Container): Root,
  program(args: {...}, body: unknown): unknown,
  installHotReload(hooks: unknown): void,
};
declare opaque type ReferencePage;
type Reference = {
  mount(container: Container, entry: unknown, args: {...}): ReferencePage,
  reload(page: ReferencePage): void,
  unmount(page: ReferencePage): void,
  ...
};
type Loaded = {
  readonly incremental: { readonly page: Page, readonly runtime: Runtime, readonly body: unknown, readonly HotReload: Class<{}> },
  readonly reference: { readonly page: Page, readonly reference: Reference, readonly entry: unknown },
};
type Mounted = { readonly args: {...}, readonly root: Root, readonly page: ReferencePage };
type Observed = { readonly incremental: Observation, readonly reference: Observation };
*/

let frames /*: { readonly incremental: Frame, readonly reference: Frame } | null */ = null;
let loaded /*: Loaded | null */ = null;
let mounted /*: Mounted | null */ = null;

function ready() /*: Loaded */ {
  if (loaded === null) throw new Error("no programs are loaded");
  return loaded;
}

function current() /*: Mounted */ {
  if (mounted === null) throw new Error("no pages are mounted");
  return mounted;
}

function both(act /*: (page: Page) => Observation */) /*: Observed */ {
  const { incremental, reference } = ready();
  return { incremental: act(incremental.page), reference: act(reference.page) };
}

const differential = {
  start() {
    frames?.incremental.remove();
    frames?.reference.remove();
    loaded = null;
    mounted = null;
    const make = () => {
      const frame = document.createElement("iframe");
      document.body.append(frame);
      return frame;
    };
    frames = { incremental: make(), reference: make() };
  },

  async prepare(origin /*: string */, version /*: number */) /*: Promise<void> */ {
    const made = frames;
    if (made === null) throw new Error("no frames are made");
    const imports = (paths /*: ReadonlyArray<string> */) =>
      `Promise.all([${paths.map((path) => `import(${JSON.stringify(`${origin}/${path}`)})`).join(", ")}])`;
    const [[incrementalPage, runtime, program, hotReload], [referencePage, reference, referenceProgram]] = await Promise.all([
      made.incremental.contentWindow.eval/*:: <Promise<[Page, Runtime, { readonly body: unknown, ... }, { readonly HotReload: Class<{}>, ... }]>> */(
        imports(["page.js", "runtime.js", `program.js?${version}`, "hot_reload.js"]),
      ),
      made.reference.contentWindow.eval/*:: <Promise<[Page, Reference, { readonly entry: unknown, ... }]>> */(
        imports(["page.js", "reference.js", `reference_program.js?${version}`]),
      ),
    ]);
    loaded = {
      incremental: { page: incrementalPage, runtime, body: program.body, HotReload: hotReload.HotReload },
      reference: { page: referencePage, reference, entry: referenceProgram.entry },
    };
  },

  mount(args /*: {...} */) /*: Observed */ {
    const { incremental, reference } = ready();
    let root /*: Root | null */ = null;
    let page /*: ReferencePage | null */ = null;
    const observed = {
      incremental: incremental.page.mount((container) => {
        incremental.runtime.installHotReload(null);
        const made = incremental.runtime.createRoot(container);
        root = made;
        made.load(incremental.runtime.program(args, incremental.body));
      }),
      reference: reference.page.mount((container) => {
        page = reference.reference.mount(container, reference.entry, args);
      }),
    };
    mounted = root !== null && page !== null ? { args, root, page } : null;
    return observed;
  },

  loadAfresh() /*: Observed */ {
    const { args, root, page } = current();
    const { incremental, reference } = ready();
    reference.reference.unmount(page);
    let remounted /*: ReferencePage | null */ = null;
    const observed = {
      incremental: incremental.page.load(() => {
        incremental.runtime.installHotReload(null);
        root.load(incremental.runtime.program(args, incremental.body));
      }),
      reference: reference.page.replace((container) => {
        remounted = reference.reference.mount(container, reference.entry, args);
      }),
    };
    mounted = remounted !== null ? { args, root, page: remounted } : null;
    return observed;
  },

  reload() /*: Observed */ {
    const { args, root, page } = current();
    const { incremental, reference } = ready();
    return {
      incremental: incremental.page.load(() => {
        incremental.runtime.installHotReload(new incremental.HotReload());
        root.load(incremental.runtime.program(args, incremental.body));
      }),
      reference: reference.page.load(() => reference.reference.reload(page)),
    };
  },

  click(label /*: number */) /*: Observed */ {
    return both((page) => page.click(label));
  },

  typeInto(label /*: number */, text /*: string */) /*: Observed */ {
    return both((page) => page.typeInto(label, text));
  },

  advance(by /*: number */) /*: Observed */ {
    return both((page) => page.advance(by));
  },
};
