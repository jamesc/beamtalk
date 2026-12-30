// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// What is typed while the page has no connection to the IDE (BT-7504), as nobody else has it
// then: LiveView forgets what it could not send when it loads the page again. It is kept in this
// tab, and goes to the IDE once that is back: the text of an editor as a draft, which the page
// offers under "Go on editing", and the message of a commit into its field.
//
// The boxes of the Workspace panel keep their text themselves (`tab_store.js`).

import { openTab, readTab, TYPED, writeTab } from "./tab_store"

const COMMIT = "commit-in"

export function keepTyped() {
  const kept = read()
  for (const form of document.querySelectorAll("form.edit[data-draft]")) {
    const { id, text, ...draft } = {
      ...JSON.parse(form.dataset.draft),
      id: form.id,
      text: form.elements.source.value,
    }
    if (text !== draft.base) kept.drafts[id] = { ...draft, text }
  }
  const message = document.getElementById(COMMIT)
  if (message) kept.commit = message.value
  writeTab(TYPED, JSON.stringify(kept))
}

// `hook` is the one of the page, which is connected again, or new.
export function giveTyped(hook) {
  const owner = document.querySelector("[data-owner]")?.dataset.owner
  if (!owner) return
  openTab(owner)
  if (!readTab(TYPED)) return
  const { drafts, commit } = read()
  for (const draft of Object.values(drafts)) hook.pushEvent("draft_kept", draft)
  const message = document.getElementById(COMMIT)
  if (commit && message && message.value === "") {
    message.value = commit
    message.dispatchEvent(new Event("input", { bubbles: true }))
  }
  writeTab(TYPED, "")
}

function read() {
  try {
    const kept = JSON.parse(readTab(TYPED) || "{}")
    return { drafts: kept.drafts || {}, commit: kept.commit || "" }
  } catch {
    return { drafts: {}, commit: "" }
  }
}
