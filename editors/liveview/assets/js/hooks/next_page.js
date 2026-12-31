// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// NextPage — the hook on the root of `/next` (ADR 0169). It paints the code on
// the page again after every change to it, puts plain code on the clipboard, and
// starts a newly opened place at its top. It also keeps in the browser whether the
// Workspace panel is folded, and closes the page.

import { copied, paint } from "./code_paint"
import { giveCommit, giveTyped } from "./typed_text"

const LEAVING = ["click", "submit", "keydown"]

export const NextPage = {
  reconnected() {
    giveTyped(this)
  },

  // On a phone the tabs can be wider than the window. The one that is open is in view, also
  // when the number on a tab before it or on itself grows. Moved by hand they stay.
  showTab() {
    const tab = this.el.querySelector(".tab.on")
    const place = tab && `${tab.id || tab.getAttribute("href")} ${tab.offsetLeft} ${tab.offsetWidth}`
    if (place !== this.tabPlace) tab?.scrollIntoView({ block: "nearest", inline: "nearest" })
    this.tabPlace = place
  },

  mounted() {
    giveTyped(this)
    let queued = false
    const repaint = () => {
      if (queued) return
      queued = true
      requestAnimationFrame(() => {
        queued = false
        giveCommit(this)
        paint(this.el)
        this.showTab()
        // After a step back or forward, once the page it asked the server for is there.
        // Until then something else may change, such as what the agent writes.
        if (this.back != null) {
          if (!isShown()) return
          scroller().scrollTo(0, this.back.page)
          list()?.scrollTo(0, this.back.list)
        }
        this.back = null
      })
    }
    // Not `updated()`: that runs for this element only, and most patches change
    // something inside it. Editors repaint themselves, so typing is left out.
    this.observer = new MutationObserver((changes) => {
      // Text that is gone again by now has no parent, and nothing to paint.
      const outside = ({ target }) => {
        const element = target.nodeType === Node.ELEMENT_NODE ? target : target.parentElement
        return element != null && !element.closest(".cm-host")
      }
      if (changes.some(outside)) {
        repaint()
      }
    })
    // On the root element, which no patch touches. A new page reads the storage before
    // it is drawn (root.html.heex), and tells the server (app.js).
    this.handleEvent("work_open", ({ open }) => {
      const work = open ? "open" : "folded"
      document.documentElement.dataset.work = work
      // A narrow window always starts folded.
      if (window.btNarrow()) return
      try {
        window.localStorage.setItem("bt.next.work", work)
      } catch {}
    })

    this.observer.observe(this.el, { childList: true, subtree: true, characterData: true })
    // The page comes back where it was, once it is shown again.
    this.observer.observe(this.el.querySelector(".body"), { attributeFilter: ["class"] })
    // What opens has no colours yet. The event does not bubble.
    this.el.addEventListener("toggle", repaint, true)
    paint(this.el)
    this.showTab()

    this.onCopy = (event) => {
      const text = copied(document.getSelection())
      if (text == null) return
      event.clipboardData.setData("text/plain", text)
      event.preventDefault()
    }
    this.el.addEventListener("copy", this.onCopy)

    // Escape on the page closes it, unless something there has a use for it.
    scroller().addEventListener("keydown", (event) => {
      if (event.key !== "Escape" || event.defaultPrevented || event.repeat) return
      if (event.metaKey || event.ctrlKey || event.altKey || event.shiftKey) return
      if (event.target.closest("input, textarea, select, [contenteditable=true], .cm-editor")) return
      if (!escapeTaken()) this.pushEvent("page_close", {})
    })
    // What had the focus is gone. On a touch screen the keyboard would come up.
    this.handleEvent("page_closed", () => {
      if (window.matchMedia("(pointer: coarse)").matches) return
      document.querySelector(".work-form:not([hidden]) :is(.cm-content, #agent-in)")?.focus()
    })

    // Opening a method on the class already shown keeps the place, so the list the
    // reader clicked in does not jump away. Any other place starts at its top, or
    // at the method or the Erlang function its address names. Back and forward return to where the reader
    // was: the page and the list scroll in elements of their own, which the browser does
    // not remember. An address can be there twice, so the number LiveView gives each step
    // counts.
    this.at = location.href
    this.step = history.state?.position
    this.seen = new Map()
    // Kept at what may lead away, not on scrolling: a patch that shortens the page
    // scrolls it too, before the address changes.
    this.keep = () => {
      // Not before the page of a step has come: what is shown is still the one before it.
      if (isShown(new URL(this.at)))
        this.seen.set(this.step, { page: scroller().scrollTop, list: list()?.scrollTop ?? 0 })
      this.back = null
    }
    for (const type of LEAVING) window.addEventListener(type, this.keep, true)
    start()

    this.onNavigate = ({ detail }) => {
      if (!detail.patch) return
      // A step back or forward: the page left is still the one shown.
      if (detail.pop) this.keep()
      const from = this.at
      this.at = location.href
      this.step = history.state?.position
      this.back = detail.pop ? (this.seen.get(this.step) ?? { page: 0, list: 0 }) : null
      if (!detail.pop && pageOf(from) !== pageOf(this.at)) requestAnimationFrame(start)
    }
    window.addEventListener("phx:navigate", this.onNavigate)
    // LiveView says nothing of a step to a page with the same address.
    this.onPop = () => {
      if (location.href === this.at) this.step = history.state?.position
    }
    window.addEventListener("popstate", this.onPop)
  },

  destroyed() {
    this.observer?.disconnect()
    for (const type of LEAVING) window.removeEventListener(type, this.keep, true)
    window.removeEventListener("phx:navigate", this.onNavigate)
    window.removeEventListener("popstate", this.onPop)
  },
}

// What had the focus is gone, and nothing else has it: the keys are for the page again,
// where the arrows scroll and Escape closes it.
export function focusPage() {
  if (document.activeElement && document.activeElement !== document.body) return
  scroller()?.focus({ preventScroll: true })
}

// Whether something open closes on Escape itself: it is there only while it is open. LiveView
// doesn't mark such a key press as used, and its own listener has run already, so the server
// can't tell either.
function escapeTaken() {
  return [...document.querySelectorAll("[phx-window-keydown][phx-key]")].some(
    (el) =>
      !el.matches("details:not([open])") && el.getAttribute("phx-key").toLowerCase() === "escape",
  )
}

function scroller() {
  return document.getElementById("page")
}

// Whether the page is that of the address: the address of a step back changes first.
export function isShown({ pathname, search } = location) {
  return document.getElementById("arrows").dataset.address === pathname + search
}

// The list beside the page: of classes, of tests or of objects.
function list() {
  return document.querySelector(".body > .list")
}

function start() {
  // The actor that is opened may be far down in what runs.
  document.querySelector("#running .item.on, #alone .item.on")?.scrollIntoView({ block: "nearest" })
  const open = document.getElementById("open-method")
  const line = document.getElementById("marked-line")
  if (open) open.closest(".sec").scrollIntoView({ block: "nearest" })
  else if (line) line.scrollIntoView({ block: "center" })
  else scroller().scrollTo(0, 0)
}

// The part of an address that is one page: a class, whichever method is open.
function pageOf(href) {
  const path = new URL(href).pathname
  return path.startsWith("/next/code/") ? path.split("/").slice(0, 4).join("/") : path
}
