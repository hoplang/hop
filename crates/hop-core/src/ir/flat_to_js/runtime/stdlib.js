// @flow strict

/*::
export type Option<out T> = { readonly _tag: "Some", readonly value: T } | { readonly _tag: "None" };
export type StorableValue =
  | string
  | number
  | boolean
  | ReadonlyArray<StorableValue>
  | { readonly [key: string]: StorableValue };
*/

export function arrayFromRange(from /*: number */, until /*: number */) /*: Array<number> */ {
  const out /*: Array<number> */ = [];
  for (let i = from; i < until; i++) out.push(i);
  return out;
}

export function arrayGet/*:: <T> */(array /*: ReadonlyArray<T> */, index /*: number */) /*: Option<T> */ {
  const item = array[index];
  return item === undefined ? { _tag: "None" } : { _tag: "Some", value: item };
}

export function arrayFind/*:: <T> */(array /*: ReadonlyArray<T> */, test /*: (item: T) => boolean */) /*: Option<T> */ {
  for (const item of array) {
    if (test(item)) return { _tag: "Some", value: item };
  }
  return { _tag: "None" };
}

export function optionMap/*:: <T, U> */(option /*: Option<T> */, f /*: (value: T) => U */) /*: Option<U> */ {
  if (option._tag === "None") return option;
  return { _tag: "Some", value: f(option.value) };
}

export function optionAndThen/*:: <T, U> */(option /*: Option<T> */, f /*: (value: T) => Option<U> */) /*: Option<U> */ {
  if (option._tag === "None") return option;
  return f(option.value);
}

export function equals(a /*: StorableValue */, b /*: StorableValue */) /*: boolean */ {
  if (a === b) return true;
  if (typeof a !== "object" || typeof b !== "object") return false;
  if (Array.isArray(a)) {
    if (!Array.isArray(b) || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (!equals(a[i], b[i])) return false;
    return true;
  }
  if (Array.isArray(b)) return false;
  for (const key in a) if (!equals(a[key], b[key])) return false;
  return true;
}

export function floatToInt(value /*: number */) /*: number */ {
  return Math.max(-2147483648, Math.min(2147483647, value)) | 0;
}

export function urlFilter(url /*: string */) /*: string */ {
  const scheme = "javascript:";
  let i = 0;
  while (i < url.length && url.charCodeAt(i) <= 32) i++;
  let matched = 0;
  for (; i < url.length && matched < scheme.length; i++) {
    let code = url.charCodeAt(i);
    if (code === 9 || code === 10 || code === 13) continue;
    if (code >= 65 && code <= 90) code |= 32;
    if (code !== scheme.charCodeAt(matched)) return url;
    matched++;
  }
  return matched === scheme.length ? "about:invalid#unsafe-url" : url;
}

export function encodeUriComponent(string /*: string */) /*: string */ {
  const encoded = encodeURIComponent(string);
  let out = "";
  let start = 0;
  for (let i = 0; i < encoded.length; i++) {
    let escape;
    switch (encoded.charCodeAt(i)) {
      case 33: escape = "%21"; break;
      case 39: escape = "%27"; break;
      case 40: escape = "%28"; break;
      case 41: escape = "%29"; break;
      case 42: escape = "%2A"; break;
      default: continue;
    }
    out += encoded.slice(start, i) + escape;
    start = i + 1;
  }
  return start === 0 ? encoded : out + encoded.slice(start);
}

export function stringLength(string /*: string */) /*: number */ {
  let length = string.length;
  for (let i = 0; i < string.length; i++) {
    const code = string.charCodeAt(i);
    if (code >= 0xdc00 && code <= 0xdfff) length--;
  }
  return length;
}

export function stringSlice(string /*: string */, start /*: number */, end /*: number */) /*: string */ {
  let unit = 0;
  let scalar = 0;
  for (; scalar < start && unit < string.length; scalar++) {
    const code = string.charCodeAt(unit);
    unit += code >= 0xd800 && code <= 0xdbff ? 2 : 1;
  }
  const from = unit;
  for (; scalar < end && unit < string.length; scalar++) {
    const code = string.charCodeAt(unit);
    unit += code >= 0xd800 && code <= 0xdbff ? 2 : 1;
  }
  return string.slice(from, unit);
}

export function intDivide(left /*: number */, right /*: number */) /*: number */ {
  return right === 0 ? 0 : Math.floor(left / right) | 0;
}

export function intRemainder(left /*: number */, right /*: number */) /*: number */ {
  return right === 0 ? left : (left - right * Math.floor(left / right)) | 0;
}
