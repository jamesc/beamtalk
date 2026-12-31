// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The Beamtalk LiveView client. Bundled by esbuild (see config/config.exs).
//
// `phoenix`, `phoenix_html`, and `phoenix_live_view` are resolved from the Mix
// deps directory via NODE_PATH (set in the esbuild config), so there is no npm
// install step — the JS ships inside the hex packages.
import "phoenix_html"
import { Socket } from "phoenix"
import { LiveSocket } from "phoenix_live_view"
import { watchConnection } from "./connection"
import { BOX, readTab } from "./hooks/tab_store"
import { Hooks } from "./hooks"

const csrfToken = document
  .querySelector("meta[name='csrf-token']")
  .getAttribute("content")

// Per-TAB workspace token (BT-2410 Wave 4). Stored in `sessionStorage`, which is
// scoped to a single browser tab and survives a page reload / socket reconnect
// of *that* tab — but is NOT shared between tabs. So:
//   * two tabs  → two distinct tokens → two isolated workspace sessions;
//   * reload / reconnect of one tab → same token → resume that tab's session.
// The token rides on the LiveSocket `params`, so the server reads it back on
// every (re)connect via `get_connect_params/1` and re-binds to the live session.
function tabToken() {
  const key = "bt_workspace_token"
  // tabToken() runs during LiveSocket construction, so a sessionStorage that
  // throws (private mode, storage disabled) must not abort init — fall back to
  // an ephemeral per-page token.
  let token = null
  try {
    token = window.sessionStorage.getItem(key)
  } catch (_err) {
    token = null
  }
  if (!token) {
    token =
      window.crypto && window.crypto.randomUUID
        ? window.crypto.randomUUID()
        : `tab-${Date.now()}-${Math.random().toString(36).slice(2)}`
    try {
      window.sessionStorage.setItem(key, token)
    } catch (_err) {
      // Storage unavailable: keep the ephemeral token for this page lifetime.
    }
  }
  return token
}

const workspaceToken = tabToken()

const liveSocket = new LiveSocket("/live", Socket, {
  longPollFallbackMs: 2500,
  // A connection that is cut without a word, as when a laptop slept, shows only by an answer
  // that doesn't come: after one or two of these, and not after a minute as with the default.
  heartbeatIntervalMs: 10000,
  hooks: Hooks,
  // Asked for again on every reconnect, when `/next`'s Workspace panel may have been
  // folded or opened since (next_page.js).
  params: () => ({
    _csrf_token: csrfToken,
    workspace_token: workspaceToken,
    work_folded: document.documentElement.dataset.work === "folded",
    work_box: readTab(BOX),
  }),
})

watchConnection(liveSocket)

// Connect if there are any LiveViews on the page.
liveSocket.connect()

// Expose liveSocket on window for web console debug logs and latency simulator:
//   >> liveSocket.enableDebug()
//   >> liveSocket.enableLatencySim(1000)  // enabled for duration of browser session
//   >> liveSocket.disableLatencySim()
window.liveSocket = liveSocket
