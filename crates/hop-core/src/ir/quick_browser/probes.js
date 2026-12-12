// @flow strict

/*::
declare function COUNT(name: string): void;
*/

const count = COUNT;

export { count as COUNT };

export function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

export function ROOT(scope /*: unknown */) /*: void */ {}

export function REGISTER_INTERVAL(scope /*: unknown */, site /*: number */, id /*: unknown */) /*: void */ {}
