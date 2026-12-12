// @flow strict

/*::
declare var harness: {
  rootScope(scope: unknown): void,
  interval(scope: unknown, site: number, id: unknown): void,
  ...
};
*/

export function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

export function COUNT(name /*: string */) /*: void */ {}

export function ROOT(scope /*: unknown */) /*: void */ {
  harness.rootScope(scope);
}

export function REGISTER_INTERVAL(scope /*: unknown */, site /*: number */, id /*: unknown */) /*: void */ {
  harness.interval(scope, site, id);
}
