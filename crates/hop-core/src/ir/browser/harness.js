function domTree(parent) {
  const out = [];
  for (const node of parent.childNodes) {
    if (node.nodeType === Node.TEXT_NODE && node.data !== "") {
      if (typeof out.at(-1) === "string") out[out.length - 1] += node.data;
      else out.push(node.data);
    } else if (node.nodeType === Node.ELEMENT_NODE) {
      const attributes = [...node.attributes].map(({ name, value }) => [name, value]);
      out.push({
        tag: node.localName,
        attributes: Object.fromEntries(attributes),
        children: domTree(node),
      });
    }
  }
  return out;
}

function checkClick(records) {
  const written = new Map();
  const removed = new Map();
  const inserted = new Set();
  for (const record of records) {
    const { target, attributeName } = record;
    if (record.type === "childList") {
      const place = [target, record.previousSibling, record.nextSibling];
      for (const node of record.removedNodes) removed.set(node, place);
      for (const node of record.addedNodes) {
        const what =
          node.nodeType === Node.ELEMENT_NODE
            ? `<${node.localName}>`
            : node.nodeType === Node.TEXT_NODE
              ? `the text ${JSON.stringify(node.data)}`
              : "a marker";
        if (inserted.has(node)) throw new Error(`a click inserts ${what} twice`);
        const from = removed.get(node);
        if (from?.every((part, index) => part === place[index])) {
          throw new Error(`a click moves ${what} back where it was`);
        }
        inserted.add(node);
      }
      continue;
    }
    const name = attributeName ?? "#text";
    const what = attributeName
      ? `the attribute ${name} of <${target.localName}>`
      : `the text ${JSON.stringify(target.data)}`;
    const names = written.get(target) ?? new Set();
    if (names.has(name)) throw new Error(`a click writes ${what} twice`);
    const value = attributeName ? target.getAttribute(name) : target.data;
    if (record.oldValue === value) throw new Error(`a click writes ${what} unchanged`);
    names.add(name);
    written.set(target, names);
  }
}

const harness = {
  page: null,

  mount(source) {
    const container = document.createElement("div");
    document.body.replaceChildren(container);
    new Function("container", `${source}\n$mount(container, entry);`)(container);
    const observer = new MutationObserver(() => {});
    observer.observe(container, {
      subtree: true,
      characterData: true,
      characterDataOldValue: true,
      attributes: true,
      attributeOldValue: true,
      childList: true,
    });
    this.page = { container, observer, labels: new WeakMap() };
  },

  elementIsDisabled(index) {
    const { container } = this.page;
    let node = container.querySelectorAll("*")[index];
    for (; node !== container; node = node.parentElement) {
      if (node.matches(":disabled")) return true;
    }
    return false;
  },

  click(index) {
    const { container, observer } = this.page;
    const errors = [];
    const listener = (event) => errors.push(event.error?.stack ?? event.message);
    window.addEventListener("error", listener);
    container.querySelectorAll("*")[index].click();
    window.removeEventListener("error", listener);
    if (errors.length > 0) throw new Error(errors.join("\n"));
    checkClick(observer.takeRecords());
  },

  serializeDom(newLabels) {
    const { container, labels } = this.page;
    const elements = [...container.querySelectorAll("*")];
    const before = elements.map((element) => labels.get(element) ?? null);
    elements.forEach((element, index) => labels.set(element, newLabels[index]));
    return JSON.stringify([domTree(container), before]);
  },
};
