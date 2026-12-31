// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The page's LiveView JS hooks. Registered on the `LiveSocket` in `app.js` under their
// PascalCase names, referenced from the server markup via `phx-hook="<Name>"`:
//
//   CmEditor          — CodeMirror 6 code editor (BT-2538, BT-2539); owns the
//                       text, selection, history and highlighting, for a method that
//                       is edited and for the boxes that take code
//   KeyboardShortcuts — Cmd/Ctrl chords → LiveView events (⌘S while editing)
//   SplitDrag         — drags the divider beside the Workspace panel; persists its
//                       place to localStorage (BT-2576)
//   NextPage          — the page of `/next` (ADR 0169): paints and copies the code
//                       shown in it, and starts each new page at its top
//   Steps             — the arrows for back and forward in the desktop app
//   NextFind          — arrow keys in "Go to anything"
//   WorkLog           — keeps the end of a list in the Workspace panel in view
//   AgentBox          — the box a question to the agent is written in
//   AskAbout          — "Ask about this" for selected text, and its key
//   AgentWaits        — the title while the agent waits and nobody looks
//   Where             — the class and the method on top of a page that is scrolled down
//   BranchLook        — notices a branch that was checked out in a terminal

import { CmEditor } from "./cm_editor"
import { KeyboardShortcuts } from "./keyboard_shortcuts"
import { SplitDrag } from "./split_drag"
import { NextPage } from "./next_page"
import { Steps } from "./steps"
import { NextFind } from "./next_find"
import { WorkLog } from "./work_log"
import { AgentBox } from "./agent_box"
import { AskAbout } from "./ask_about"
import { AgentWaits } from "./agent_waits"
import { BranchLook } from "./branch_look"
import { Look } from "./look"
import { Where } from "./where"

export const Hooks = {
  CmEditor,
  KeyboardShortcuts,
  SplitDrag,
  NextPage,
  Steps,
  NextFind,
  WorkLog,
  AgentBox,
  AskAbout,
  AgentWaits,
  BranchLook,
  Look,
  Where,
}
