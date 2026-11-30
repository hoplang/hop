// @flow strict

/*::
import type { DomElement, Html, Mounted } from "../ir/flat_to_js/runtime";
import { $mount } from "../ir/flat_to_js/runtime";
declare var document: { readonly head: DomElement, ... };
*/

function mountPage/*:: <A> */(
  container /*: DomElement */,
  args /*: A */,
  head /*: ((args: A) => Html) | null */,
  body /*: (args: A) => Html */,
) /*: Mounted */ {
  const headMount = head ? $mount(document.head, () => head(args)) : null;
  let bodyMount;
  try {
    bodyMount = $mount(container, () => body(args));
  } catch (error) {
    headMount?.unmount();
    throw error;
  }
  return {
    unmount() {
      headMount?.unmount();
      bodyMount.unmount();
    },
  };
}
