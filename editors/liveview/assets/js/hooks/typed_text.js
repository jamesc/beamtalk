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
    else delete kept.drafts[id]
  }
  const message = document.getElementById(COMMIT)
  if (message) kept.commit = message.value
  writeKept(kept)
}

// `hook` is the one of the page, which is connected again, or new.
export function giveTyped(hook) {
  const owner = document.querySelector("[data-owner]")?.dataset.owner
  if (!owner) return
  openTab(owner)
  if (!readTab(TYPED)) return
  const { drafts, commit } = read()
  // The connection can end again before the IDE has it, so it is kept until the answer.
  for (const [id, draft] of Object.entries(drafts)) {
    hook.pushEvent("draft_kept", draft, () => forget(id, draft.text))
  }
  hook.commitWaits = commit !== ""
  giveCommit(hook)
}

// The field is there once the project has told its changes, which can be later than the IDE is
// back. So this is called again when the page changes.
export function giveCommit(hook) {
  const message = document.getElementById(COMMIT)
  if (!hook.commitWaits || !message) return
  hook.commitWaits = false
  const kept = read()
  if (kept.commit && message.value === "") {
    message.value = kept.commit
    message.dispatchEvent(new Event("input", { bubbles: true }))
  }
  writeKept({ ...kept, commit: "" })
}

function forget(id, text) {
  const kept = read()
  if (kept.drafts[id]?.text === text) delete kept.drafts[id]
  writeKept(kept)
}

function writeKept(kept) {
  const isEmpty = Object.keys(kept.drafts).length === 0 && !kept.commit
  writeTab(TYPED, isEmpty ? "" : JSON.stringify(kept))
}

function read() {
  try {
    const kept = JSON.parse(readTab(TYPED) || "{}")
    return { drafts: kept.drafts || {}, commit: kept.commit || "" }
  } catch {
    return { drafts: {}, commit: "" }
  }
}
