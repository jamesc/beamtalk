// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// What the page does while it has no connection to the IDE (BT-7504): it stays, says so
// in one line, and goes on by itself. Nothing on it can be pressed then, as nobody would
// hear of it. Willow's pages do the same.

import { keepTyped } from "./hooks/typed_text"

const SAY = "Not connected to the IDE. What you type is kept."
// A connection that is back sooner than this is not worth a word.
const SOON = 2500
const PRESSED = "a, button, summary[phx-click], [phx-click]"

const wait = (ms) => new Promise((done) => setTimeout(done, ms))

// Whether the IDE answers at all: also that there is no such page, or the way to a login. A
// proxy in front of it says with 502 or 503 that it is not there.
async function answers(address) {
  const stop = new AbortController()
  const timer = setTimeout(() => stop.abort(), 10000)
  try {
    const { status } = await fetch(address, {
      cache: "no-store",
      redirect: "manual",
      signal: stop.signal,
    })
    return status < 500
  } catch {
    return false
  } finally {
    clearTimeout(timer)
    stop.abort()
  }
}

// LiveView loads the page again when a connection was closed or an answer didn't come. If the
// IDE isn't there, the browser would show its own error page in place of this one, and that has
// no script that could bring it back.
function loadOnceItAnswers(liveSocket) {
  const { reloadWithJitter, redirect } = liveSocket
  // Of several that come in the meantime the last one counts.
  let next = null
  const after = async (address, go) => {
    const waiting = next !== null
    next = { address, go }
    if (waiting) return
    let last
    do {
      last = next
      while (!(await answers(last.address))) await wait(2000)
    } while (last !== next)
    next = null
    last.go()
  }
  liveSocket.reloadWithJitter = (...all) => {
    liveSocket.disconnect()
    after(location.href, () => reloadWithJitter.apply(liveSocket, all))
  }
  liveSocket.redirect = (to, ...more) => after(to, () => redirect.call(liveSocket, to, ...more))
}

export function watchConnection(liveSocket) {
  loadOnceItAnswers(liveSocket)

  const main = document.querySelector("[data-phx-main]")
  if (!main) return
  const isLost = () => main.classList.contains("phx-error")

  let timer = null
  let lost = false
  const say = () => {
    clearTimeout(timer)
    timer = null
    document.documentElement.dataset.lost = ""
    const line = document.getElementById("not-connected")
    if (line && line.textContent !== SAY) line.textContent = SAY
  }
  const look = () => {
    if (isLost()) {
      if (!lost) keepTyped()
      lost = true
      if (timer === null && !("lost" in document.documentElement.dataset)) {
        timer = setTimeout(say, SOON)
      }
      return
    }
    lost = false
    clearTimeout(timer)
    timer = null
    delete document.documentElement.dataset.lost
    const line = document.getElementById("not-connected")
    if (line) line.textContent = ""
  }
  new MutationObserver(look).observe(main, { attributeFilter: ["class"] })
  look()

  // After the editors have put their text into the form.
  window.addEventListener("input", () => isLost() && keepTyped())

  // Before LiveView and the hooks see it. The line is the answer to a press, so it comes at once.
  const refuse = (event) => {
    event.preventDefault()
    event.stopImmediatePropagation()
    say()
  }
  window.addEventListener(
    "click",
    (event) => {
      if (!isLost()) return
      const pressed = event.target.closest?.(PRESSED)
      // Another tab, or the desktop app, which is there without the IDE's connection.
      if (pressed && pressed.target !== "_blank") refuse(event)
    },
    true,
  )
  window.addEventListener("submit", (event) => isLost() && refuse(event), true)
  // Also a step back or forward.
  window.addEventListener("phx:before-navigate", (event) => {
    if (!isLost()) return
    event.preventDefault()
    say()
  })
}
