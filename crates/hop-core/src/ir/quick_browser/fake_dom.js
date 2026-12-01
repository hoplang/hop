// @flow strict

class Node {
  parentNode /*: Node | null */ = null;
  firstChild /*: Node | null */ = null;
  lastChild /*: Node | null */ = null;
  nextSibling /*: Node | null */ = null;
  previousSibling /*: Node | null */ = null;

  insertBefore(node /*: Node */, before /*: Node | null */) /*: Node */ {
    node.parentNode?.removeChild(node);
    const previous = before ? before.previousSibling : this.lastChild;
    node.parentNode = this;
    node.nextSibling = before;
    node.previousSibling = previous;
    if (previous) previous.nextSibling = node;
    else this.firstChild = node;
    if (before) before.previousSibling = node;
    else this.lastChild = node;
    return node;
  }

  removeChild(child /*: Node */) /*: Node */ {
    if (child.previousSibling) child.previousSibling.nextSibling = child.nextSibling;
    else this.firstChild = child.nextSibling;
    if (child.nextSibling) child.nextSibling.previousSibling = child.previousSibling;
    else this.lastChild = child.previousSibling;
    child.parentNode = null;
    child.nextSibling = null;
    child.previousSibling = null;
    return child;
  }
}

class Text extends Node {
  data /*: string */;

  constructor(data /*: string */) {
    super();
    this.data = data;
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
      this.insertBefore(typeof node === "string" ? new Text(node) : node, null);
    }
  }

  setAttribute(name /*: string */, value /*: string */) /*: void */ {
    const attributes = this.attributes ?? new Map();
    attributes.set(name, value);
    this.attributes = attributes;
  }

  toggleAttribute(name /*: string */, force /*: boolean */) /*: boolean */ {
    if (force) this.setAttribute(name, "");
    else this.attributes?.delete(name);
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
  createTextNode: (data /*: string */) /*: Text */ => new Text(data),
  createComment: (data /*: string */) /*: Comment */ => new Comment(),
  createElement: (tag /*: string */) /*: Element */ => new Element(tag),
};

const fakeContainer = new Element("body");

function fakeElements(tag /*: string */) /*: Array<Element> */ {
  const out /*: Array<Element> */ = [];
  const walk = (node /*: Node */) /*: void */ => {
    for (let child = node.firstChild; child; child = child.nextSibling) {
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

  count(tag /*: string */) /*: number */ {
    return fakeElements(tag).length;
  },
};
