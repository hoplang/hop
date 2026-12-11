// @flow strict

/*::
declare function COUNT(name: string): void;
*/

function ASSERT(cond /*: boolean */, msg /*: string */) /*: asserts cond */ {
  if (!cond) throw new Error(msg);
}

class Node {
  _parent /*: Node | null */ = null;
  _first /*: Node | null */ = null;
  _last /*: Node | null */ = null;
  _next /*: Node | null */ = null;
  _previous /*: Node | null */ = null;

  // flowlint-next-line unsafe-getters-setters:off
  get parentNode() /*: Node | null */ {
    COUNT("dom_read parent_node");
    return this._parent;
  }

  // flowlint-next-line unsafe-getters-setters:off
  get nextSibling() /*: Node | null */ {
    COUNT("dom_read next_sibling");
    return this._next;
  }

  // flowlint-next-line unsafe-getters-setters:off
  get firstChild() /*: Node | null */ {
    COUNT("dom_read first_child");
    return this._first;
  }

  cloneNode(deep /*: boolean */) /*: Node */ {
    COUNT("dom_create clone_node");
    return this._clone(deep);
  }

  _clone(deep /*: boolean */) /*: Node */ {
    throw new Error("a node of this kind is not cloned");
  }

  insertBefore(node /*: Node */, before /*: Node | null */) /*: Node */ {
    COUNT("dom_write insert_before");
    return this._insert(node, before);
  }

  removeChild(child /*: Node */) /*: Node */ {
    COUNT("dom_write remove_child");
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
    COUNT("dom_read data");
    return this._data;
  }

  // flowlint-next-line unsafe-getters-setters:off
  set data(data /*: string */) /*: void */ {
    COUNT("dom_write data");
    this._data = data;
  }

  _clone(deep /*: boolean */) /*: Node */ {
    return new Text(this._data);
  }
}

class Comment extends Node {
  _clone(deep /*: boolean */) /*: Node */ {
    return new Comment();
  }
}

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

  appendChild(node /*: Node */) /*: Node */ {
    COUNT("dom_write append_child");
    return this._insert(node, null);
  }

  _clone(deep /*: boolean */) /*: Node */ {
    const clone = new Element(this.localName);
    if (this.attributes) clone.attributes = new Map(this.attributes);
    if (deep) for (let child = this._first; child; child = child._next) clone._insert(child._clone(true), null);
    return clone;
  }

  // flowlint-next-line unsafe-getters-setters:off
  set textContent(text /*: string */) /*: void */ {
    COUNT("dom_write text_content");
    while (this._first) this._remove(this._first);
    if (text !== "") this._insert(new Text(text), null);
  }

  setAttribute(name /*: string */, value /*: string */) /*: void */ {
    COUNT("dom_write set_attr");
    const attributes = this.attributes ?? new Map();
    attributes.set(name, value);
    this.attributes = attributes;
  }

  toggleAttribute(name /*: string */, force /*: boolean */) /*: boolean */ {
    COUNT("dom_write toggle_attr");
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
    COUNT("dom_create create_text_node");
    return new Text(data);
  },
  createComment: (data /*: string */) /*: Comment */ => {
    COUNT("dom_create create_comment");
    return new Comment();
  },
  createElement: (tag /*: string */) /*: Element */ => {
    COUNT("dom_create create_element");
    return new Element(tag);
  },
  createElementNS: (namespace /*: string */, tag /*: string */) /*: Element */ => {
    COUNT("dom_create create_element_ns");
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
};
