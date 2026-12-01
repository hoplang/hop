// @flow strict

const ops = {
  created: 0,
  inserted: 0,
  removed: 0,
  attributes: 0,
  texts: 0,
  reads: 0,
};

class Node {
  _parent /*: Node | null */ = null;
  _first /*: Node | null */ = null;
  _last /*: Node | null */ = null;
  _next /*: Node | null */ = null;
  _previous /*: Node | null */ = null;

  // flowlint-next-line unsafe-getters-setters:off
  get parentNode() /*: Node | null */ {
    ops.reads++;
    return this._parent;
  }

  // flowlint-next-line unsafe-getters-setters:off
  get nextSibling() /*: Node | null */ {
    ops.reads++;
    return this._next;
  }

  insertBefore(node /*: Node */, before /*: Node | null */) /*: Node */ {
    ops.inserted++;
    return this._insert(node, before);
  }

  removeChild(child /*: Node */) /*: Node */ {
    ops.removed++;
    return this._remove(child);
  }

  _insert(node /*: Node */, before /*: Node | null */) /*: Node */ {
    node._parent?._remove(node);
    const previous = before ? before._previous : this._last;
    node._parent = this;
    node._next = before;
    node._previous = previous;
    if (previous) previous._next = node;
    else this._first = node;
    if (before) before._previous = node;
    else this._last = node;
    return node;
  }

  _remove(child /*: Node */) /*: Node */ {
    if (child._previous) child._previous._next = child._next;
    else this._first = child._next;
    if (child._next) child._next._previous = child._previous;
    else this._last = child._previous;
    child._parent = null;
    child._next = null;
    child._previous = null;
    return child;
  }
}

class Text extends Node {
  _data /*: string */;

  constructor(data /*: string */) {
    super();
    this._data = data;
  }

  // flowlint-next-line unsafe-getters-setters:off
  get data() /*: string */ {
    ops.reads++;
    return this._data;
  }

  // flowlint-next-line unsafe-getters-setters:off
  set data(data /*: string */) /*: void */ {
    ops.texts++;
    this._data = data;
  }
}

class Comment extends Node {}

/*::
type Listener = (event: { readonly target: Node }) => void;
*/

class Element extends Node {
  /*:: readonly */ localName /*: string */;
  attributes /*: Map<string, string> | null */ = null;
  listeners /*: Array<Listener> | null */ = null;

  constructor(localName /*: string */) {
    super();
    this.localName = localName;
  }

  append(...nodes /*: Array<Node | string> */) /*: void */ {
    for (let i = 0; i < nodes.length; i++) {
      const node = nodes[i];
      if (typeof node === "string") ops.created++;
      ops.inserted++;
      this._insert(typeof node === "string" ? new Text(node) : node, null);
    }
  }

  setAttribute(name /*: string */, value /*: string */) /*: void */ {
    ops.attributes++;
    const attributes = this.attributes ?? new Map();
    attributes.set(name, value);
    this.attributes = attributes;
  }

  toggleAttribute(name /*: string */, force /*: boolean */) /*: boolean */ {
    ops.attributes++;
    if (force) {
      const attributes = this.attributes ?? new Map();
      attributes.set(name, "");
      this.attributes = attributes;
    } else this.attributes?.delete(name);
    return force;
  }

  addEventListener(type /*: string */, listener /*: Listener */) /*: void */ {
    const listeners = this.listeners ?? [];
    listeners.push(listener);
    this.listeners = listeners;
  }

  removeEventListener(type /*: string */, listener /*: Listener */) /*: void */ {
    const index = this.listeners?.indexOf(listener) ?? -1;
    if (index >= 0) this.listeners?.splice(index, 1);
  }
}

const document = {
  head: new Element("head"),
  createTextNode: (data /*: string */) /*: Text */ => {
    ops.created++;
    return new Text(data);
  },
  createComment: (data /*: string */) /*: Comment */ => {
    ops.created++;
    return new Comment();
  },
  createElement: (tag /*: string */) /*: Element */ => {
    ops.created++;
    return new Element(tag);
  },
};

const fakeContainer = new Element("body");

function fakeElements(tag /*: string */) /*: Array<Element> */ {
  const out /*: Array<Element> */ = [];
  const walk = (node /*: Node */) /*: void */ => {
    for (let child = node._first; child; child = child._next) {
      if (child instanceof Element && child.localName === tag) out.push(child);
      walk(child);
    }
  };
  walk(fakeContainer);
  return out;
}

let fakeTarget /*: Element | null */ = null;

const fakeDom = {
  container: fakeContainer,
  ops,

  target(tag /*: string */, index /*: number */) /*: void */ {
    fakeTarget = fakeElements(tag)[index] ?? null;
    if (!fakeTarget) throw new Error(`there is no ${tag} number ${index}`);
  },

  click() /*: void */ {
    const target = fakeTarget;
    if (!target) throw new Error("a click has no target");
    fakeTarget = null;
    const listeners = fakeContainer.listeners ?? [];
    for (let i = 0; i < listeners.length; i++) listeners[i]({ target });
  },

  count(tag /*: string */) /*: number */ {
    return fakeElements(tag).length;
  },

  reset() /*: void */ {
    ops.created = 0;
    ops.inserted = 0;
    ops.removed = 0;
    ops.attributes = 0;
    ops.texts = 0;
    ops.reads = 0;
  },
};
