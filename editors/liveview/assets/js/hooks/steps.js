// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Steps — the arrows for back and forward in the bar of `/next`, which only the desktop
// app shows. A page can't ask the browser whether there is anything to go back to, nor
// what: this keeps the pages of this window itself, by the number LiveView gives each.

import { focusPage, isShown } from "./next_page"
import { readTab, writeTab } from "./tab_store"

const KEPT = "next:steps"

// `phx:navigate` comes for a new address and for one that takes the place of another.
let added = false
const push = history.pushState
const replace = history.replaceState
// LiveView counts a step also when no page is added. The page keeps its number: the one ahead may
// have the next.
history.replaceState = function (state, title, url) {
  const position = this.state?.position
  replace.call(this, position == null ? state : { ...state, position }, title, url)
}
// The server also sends the address that is there already, for example after an edit. As a step
// of its own it would lead nowhere: LiveView doesn't act on a way back to the same address.
history.pushState = function (state, title, url) {
  if (new URL(url ?? "", location.href).href === location.href) {
    this.replaceState(state, title, url)
  } else {
    // LiveView doesn't count a step between two pages with the same address, so its number can be
    // one that is taken.
    const position = Math.max(state?.position ?? 0, number() + 1)
    push.call(this, { ...state, position }, title, url)
    added = true
  }
}

export const Steps = {
  mounted() {
    const { pages, at } = kept()
    // A page that was loaded again is where it was, and what it can go to is too.
    const known = pages[at]?.number === number() && pages[at].path === path()
    this.pages = known ? pages : [here()]
    this.at = known ? at : 0
    this.show()

    this.onNavigate = ({ detail }) => {
      if (detail.pop) {
        this.at = this.pages.findIndex((page) => page.number === number())
        if (this.at < 0) {
          this.pages = [here()]
          this.at = 0
        }
      } else {
        if (added) this.at += 1
        this.pages = [...this.pages.slice(0, this.at), here(), ...(added ? [] : this.pages.slice(this.at + 1))]
      }
      added = false
      this.show()
    }
    window.addEventListener("phx:navigate", this.onNavigate)
    // A key goes to a page with the same address too, and LiveView says nothing of it.
    this.onPop = () => {
      const at = this.pages.findIndex((page) => page.number === number())
      if (at < 0 || this.pages[at].path !== this.pages[this.at].path) return
      this.at = at
      this.show()
    }
    window.addEventListener("popstate", this.onPop)

    const [back, forward] = this.el.children
    back.addEventListener("click", () => history.go(this.next(-1) - this.at))
    forward.addEventListener("click", () => history.go(this.next(1) - this.at))
  },

  updated() {
    this.show()
  },

  destroyed() {
    window.removeEventListener("phx:navigate", this.onNavigate)
    window.removeEventListener("popstate", this.onPop)
  },

  // Where an arrow leads: the next page with another address. An actor that got a name has the
  // same one twice, if it was open by its pid before.
  next(way) {
    let to = this.at + way
    while (this.pages[to]?.path === this.pages[this.at].path) to += way
    return to
  },

  show() {
    if (isShown()) this.pages[this.at].title = this.el.dataset.title
    writeTab(KEPT, JSON.stringify({ pages: this.pages, at: this.at }))

    const mac = "mac" in document.documentElement.dataset
    const [back, forward] = this.el.children
    // A browser forgets the first ones of a long way.
    const after = this.pages.length - 1 - this.at
    label(back, "Back", history.length - 1 - after >= this.at - this.next(-1) && this.pages[this.next(-1)], mac ? "⌘[" : "Alt+←")
    label(forward, "Forward", this.pages[this.next(1)], mac ? "⌘]" : "Alt+→")
  },
}

function label(button, word, page, key) {
  const text = page?.title ? `${word} to ${page.title}` : word
  button.title = `${text} (${key})`
  button.setAttribute("aria-label", text)
  const focused = document.activeElement === button
  button.disabled = !page
  if (focused && !page) {
    button.blur()
    focusPage()
  }
}

function here() {
  return { number: number(), path: path() }
}

function number() {
  return history.state?.position ?? 0
}

function path() {
  return location.pathname + location.search
}

function kept() {
  try {
    const { pages, at } = JSON.parse(readTab(KEPT))
    if (Array.isArray(pages) && Number.isInteger(at)) return { pages, at }
  } catch {}
  return { pages: [], at: 0 }
}
