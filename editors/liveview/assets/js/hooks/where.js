// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Where — the line on top of a long page that says which class and method one is in, while
// the class's name is scrolled out of view. A press goes back to the top.

export const Where = {
  mounted() {
    this.observer = new IntersectionObserver(
      ([{ isIntersecting, boundingClientRect, rootBounds }]) => {
        // On the root element, which no patch touches. Not for a name that is further down.
        const above = !isIntersecting && boundingClientRect.top < (rootBounds?.top ?? 0)
        document.documentElement.toggleAttribute("data-below", above)
      },
      { root: document.getElementById("page") },
    )
    this.watch()
    this.el.addEventListener("click", () => document.getElementById("page").scrollTo(0, 0))
  },
  updated() {
    this.watch()
  },
  watch() {
    const name = this.el.parentElement.querySelector("h1")
    if (name === this.name) return
    this.observer.disconnect()
    this.name = name
    if (name) this.observer.observe(name)
  },
  destroyed() {
    this.observer.disconnect()
    document.documentElement.removeAttribute("data-below")
  },
}
