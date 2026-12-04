// @flow strict

export function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

export function COUNT(name /*: string */) /*: void */ {}

export function ROOT(scope /*: unknown */) /*: void */ {}
