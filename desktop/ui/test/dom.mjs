// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// As much of a page as `list.js` uses, so that its tests need no browser and no
// package: elements, one listener list per element, bubbling, and selectors made
// of tags, classes, attributes and `:not([attribute])`.

class Element {
  constructor(tag) {
    this.tag = tag;
    this.className = "";
    this.children = [];
    this.parent = null;
    this.attributes = {};
    this.dataset = {};
    this.hidden = false;
    this.value = "";
    this.ownText = "";
    this.listeners = {};
  }

  get textContent() {
    return this.ownText + this.children.map((c) => c.textContent).join("");
  }
  set textContent(text) {
    this.children = [];
    this.ownText = text;
  }
  get classList() {
    const names = () => this.className.split(" ").filter(Boolean);
    return {
      toggle: (name, on) => {
        const rest = names().filter((n) => n !== name);
        this.className = (on ? [...rest, name] : rest).join(" ");
      },
    };
  }
  get selectionStart() {
    return this.cursor ?? this.value.length;
  }
  get selectionEnd() {
    return this.selectionStart;
  }

  setAttribute(name, value) {
    this.attributes[name] = value;
  }
  append(...children) {
    for (const child of children) {
      child.parent?.remove(child);
      child.parent = this;
      this.children.push(child);
    }
  }
  remove(child) {
    this.children = this.children.filter((c) => c !== child);
    child.parent = null;
  }
  replaceChildren(...children) {
    for (const child of [...this.children]) this.remove(child);
    this.append(...children);
  }
  after(sibling) {
    this.parent?.append(sibling);
  }
  contains(other) {
    for (let e = other; e; e = e.parent) if (e === this) return true;
    return false;
  }
  scrollIntoView() {}
  focus() {
    globalThis.document.activeElement = this;
  }

  #is(selector) {
    if (selector === "") return true;
    const [, not, attribute] = selector.match(/^(:not\()?\[([\w-]+)\]\)?/) ?? [];
    if (attribute) {
      const data = attribute.replace(/^data-/, "");
      const has = attribute === "hidden" ? this.hidden : data in this.dataset;
      return has !== Boolean(not) && this.#is(selector.replace(/^[^\]]+\]\)?/, ""));
    }
    const [part, dot, name] = selector.match(/^(\.?)([\w-]+)/);
    const fits = dot ? this.className.split(" ").includes(name) : this.tag === name;
    return fits && this.#is(selector.slice(part.length));
  }
  matches(selector) {
    const parts = selector.split(" ");
    if (!this.#is(parts.pop())) return false;
    if (parts.length === 0) return true;
    for (let e = this.parent; e; e = e.parent) {
      if (e.matches(parts.join(" "))) return true;
    }
    return false;
  }
  closest(selector) {
    for (let e = this; e; e = e.parent) if (e.matches(selector)) return e;
    return null;
  }
  querySelectorAll(selector) {
    return this.children.flatMap((child) => [
      ...(child.matches(selector) ? [child] : []),
      ...child.querySelectorAll(selector),
    ]);
  }
  querySelector(selector) {
    return this.querySelectorAll(selector)[0] ?? null;
  }

  addEventListener(type, listener) {
    (this.listeners[type] ??= []).push(listener);
  }
  // Answers whether the event was used (its default prevented).
  fire(type, event = {}) {
    let used = false;
    const sent = { target: this, preventDefault: () => (used = true), ...event };
    const { document } = globalThis;
    const above = (e) => e.parent ?? (e === document ? null : document);
    for (let e = this; e; e = above(e)) {
      for (const listener of e.listeners[type] ?? []) listener(sent);
    }
    return used;
  }
}

export function page() {
  const createElement = (tag) => new Element(tag);
  const body = createElement("body");
  globalThis.document = {
    body,
    createElement,
    activeElement: body,
    listeners: {},
    addEventListener: body.addEventListener,
    querySelector: (selector) => body.querySelector(selector),
  };
  const [field, box] = [createElement("input"), createElement("ul")];
  body.append(field, box);
  field.focus();
  return { field, box };
}
