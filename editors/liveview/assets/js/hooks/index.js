// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The cockpit's LiveView JS hooks (BT-2485, epic BT-2482 Phase 1). Registered
// on the `LiveSocket` in `app.js` under their PascalCase names, referenced from
// the server markup via `phx-hook="<Name>"`:
//
//   CmEditor          — CodeMirror 6 code editor (BT-2538, BT-2539); owns the
//                       text, selection, history and highlighting for both the
//                       workspace eval input and the method-editor tabs. Replaced
//                       the CodeEditor overlay + SelectionTracker, now retired.
//   ReplInput         — the REPL tab's bottom-pinned composer (BT-2543): a
//                       CodeMirror input where Enter submits and ↑/↓ recall
//                       history at the edges (a CmEditor sibling, terminal idiom).
//   KeyboardShortcuts — Cmd/Ctrl chords → LiveView events (⌘S/⌘D/⌘P/⌘I)
//   TweaksPanel       — appearance panel (theme/accent/syntax/density/fonts);
//                       flips :root CSS vars + persists to localStorage (BT-2487)
//   FieldFlash        — pulses the Inspector's changed ivar cells on a live
//                       per-object change refresh (BT-2492, backend BT-2489)
//   OmniSearch        — top-bar symbol search keyboard nav (arrow/enter/escape);
//                       filtering is server-side, the hook drives the highlight
//                       + open (BT-2495, epic BT-2482 Phase 3)
//   WindowDrag        — drags a floating inspector window by its title bar and
//                       raises it to the front on click; reports the final
//                       position on drop (BT-2493, epic BT-2482 Phase 3)
//   SplitDrag         — drags a cockpit divider to resize stacked panels
//                       (class/method, bindings/inspector) or a side column's
//                       width; persists the size to localStorage (BT-2576)
//   NextPage          — the page of `/next` (ADR 0169): paints and copies the code
//                       shown in it, and starts each new page at its top
//   NextFind          — arrow keys in `/next`'s "Go to anything"
//   WorkLog           — keeps the end of a list in `/next`'s panel in view
//   AgentBox          — the box a question to the agent is written in
//   AskAbout          — "Ask about this" for selected text, and its key
//   AgentWaits        — the title of `/next` while the agent waits and nobody looks
//
// The Workspace dock and method editor (later Phase 1 issues) build on these.

import { CmEditor } from "./cm_editor"
import { ReplInput } from "./repl_input"
import { KeyboardShortcuts } from "./keyboard_shortcuts"
import { TweaksPanel } from "./tweaks_panel"
import { FieldFlash } from "./field_flash"
import { OmniSearch } from "./omni_search"
import { WindowDrag } from "./window_drag"
import { SplitDrag } from "./split_drag"
import { ScrollToSelected } from "./scroll_to_selected"
import { NextPage } from "./next_page"
import { NextFind } from "./next_find"
import { WorkLog } from "./work_log"
import { AgentBox } from "./agent_box"
import { AskAbout } from "./ask_about"
import { AgentWaits } from "./agent_waits"

export const Hooks = {
  CmEditor,
  ReplInput,
  KeyboardShortcuts,
  TweaksPanel,
  FieldFlash,
  OmniSearch,
  WindowDrag,
  SplitDrag,
  ScrollToSelected,
  NextPage,
  NextFind,
  WorkLog,
  AgentBox,
  AskAbout,
  AgentWaits,
}
