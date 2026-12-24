// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Text kept in this browser tab, still there after the page is loaded again. A
// browser can refuse storage, or have no room: the text is then only on the page.

export function readTab(key) {
  try {
    return window.sessionStorage.getItem(key)
  } catch {
    return null
  }
}

export function writeTab(key, text) {
  try {
    window.sessionStorage.setItem(key, text)
  } catch {}
}
