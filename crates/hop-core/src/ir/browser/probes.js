// @flow strict

let latest /*: unknown */ = null;

export function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

export function COUNT(name /*: string */) /*: void */ {}

export function ROOT(scope /*: unknown */) /*: void */ {
  latest = scope;
}

export function REGISTER_INTERVAL(scope /*: unknown */, site /*: number */, id /*: unknown */) /*: void */ {}

export function latestRoot() /*: unknown */ {
  return latest;
}
