// @flow strict

/*::
import type { DomElement, Html, Runtime } from "../ir/flat_to_js/runtime";
declare var $: Runtime;
declare var document: { readonly head: DomElement, ... };

export type Page = { unmount(): void };
*/

function mountPage/*:: <A> */(
  container /*: DomElement */,
  args /*: A */,
  head /*: ((args: A) => Html) | null */,
  body /*: (args: A) => Html */,
) /*: Page */ {
  const headMount = head ? $.mount(document.head, () => head(args)) : null;
  const bodyMount = $.mount(container, () => body(args));
  return {
    unmount() {
      headMount?.unmount();
      bodyMount.unmount();
    },
  };
}
