// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// AgentBox — the box a question to the agent is written in (BT-7277). Enter sends and
// Shift-Enter makes a new line; on a touch device Enter makes a new line. The box
// grows with its text, and is emptied once the question was taken. A message that waits for
// the end of a turn comes back into it to be changed (BT-7342). While the agent works,
// Alt-Enter sends for after the turn, as the small button does (BT-7397).

// What is written is kept in the browser tab, as the code beside it is. The two share one
// place, and this hook takes a text along when the box changes what it does (BT-7359).

import { BOX, QUESTION, openTab, readTab, writeTab } from "./tab_store"

export const AgentBox = {
  mounted() {
    const touch = window.matchMedia("(pointer: coarse)")
    const fit = () => {
      writeTab(QUESTION, this.el.value)
      this.el.style.height = "auto"
      // Not shown, it has no height yet: it is done again when it has a width.
      if (this.el.scrollHeight > 0) this.el.style.height = `${this.el.scrollHeight}px`
    }
    // Always there, if not always shown: what the person wants counts, even before the page
    // knows that the agent works.
    const after = () => document.getElementById("agent-send-after")
    openTab(this.el.dataset.owner)
    this.el.value = readTab(QUESTION) || this.el.value
    fit()
    // Another width breaks the lines elsewhere.
    let width = this.el.clientWidth
    this.sizes = new ResizeObserver(() => {
      if (this.el.clientWidth !== width) fit()
      width = this.el.clientWidth
    })
    this.sizes.observe(this.el)
    this.el.addEventListener("input", fit)
    this.el.addEventListener("keydown", (event) => {
      if (event.key !== "Enter" || event.shiftKey || event.isComposing) return
      if (touch.matches && !event.ctrlKey && !event.metaKey) return
      event.preventDefault()
      this.el.form.requestSubmit(event.altKey ? after() : null)
    })
    // Pictures, pasted or dropped. The server says which of them it takes.
    const add = (event, files) => {
      if (files.length === 0) return
      event.preventDefault()
      this.upload("agent_pictures", files)
    }
    this.el.addEventListener("paste", (event) => {
      // Copied text can come with a picture of itself.
      if (event.clipboardData.types.includes("text/plain")) return
      add(event, [...event.clipboardData.files])
    })
    this.el.form.addEventListener("dragover", (event) => {
      if (event.dataTransfer.types.includes("Files")) event.preventDefault()
    })
    this.el.form.addEventListener("drop", (event) => add(event, [...event.dataTransfer.files]))
    // One at a time: until the server has answered, the box still holds what was sent, and
    // sending again would send it twice. What was written on by then goes afterwards.
    this.forget()
    this.el.form.addEventListener("submit", (event) => {
      const pictures = this.el.form.querySelector(".pictures") !== null
      const empty = this.el.value.trim() === "" && !pictures
      if (this.sent === null && !empty) {
        this.sent = this.el.value
        return
      }
      if (!empty) {
        this.again = true
        this.after = event.submitter?.name === "after"
      }
      event.preventDefault()
      event.stopPropagation()
    })
    // Only what was sent goes: someone may have written on in the meantime.
    this.handleEvent("agent_asked", () => {
      const { sent, again } = this
      const button = this.after ? after() : null
      this.forget()
      if (sent && this.el.value.startsWith(sent)) this.el.value = this.el.value.slice(sent.length)
      fit()
      if (again && this.el.value.trim() !== "") this.el.form.requestSubmit(button)
    })
    this.handleEvent("agent_not_asked", () => this.forget())
    this.handleEvent("box_switched", ({ mode, move }) => {
      writeTab(BOX, mode)
      const work = document.getElementById("work-cm")
      const code = document.getElementById("work-src").value
      const setCode = (text) =>
        work.dispatchEvent(new CustomEvent("bt:write", { detail: { text } }))
      // Each mode keeps its text if the other one has some, too.
      if (mode === "ask") {
        if (move && this.el.value.trim() === "" && code.trim() !== "") {
          this.el.value = code
          setCode("")
        }
        fit()
        this.el.focus()
        this.el.setSelectionRange(this.el.value.length, this.el.value.length)
      } else {
        // What is on its way to the agent stays until the answer is here.
        if (move && this.sent === null && code.trim() === "" && this.el.value.trim() !== "") {
          setCode(this.el.value)
          this.el.value = ""
          fit()
        }
        work.cmView?.focus()
      }
    })
    // A waiting message to change. What was being written stays below it.
    this.handleEvent("agent_text", ({ text }) => {
      // What was sent stays in front, where `agent_asked` takes it away.
      const { value } = this.el
      const sent = this.sent !== null && value.startsWith(this.sent) ? this.sent : ""
      const rest = value.slice(sent.length)
      // The empty line counts as sent: refused, the two texts are still apart.
      if (sent && !sent.endsWith("\n\n")) this.sent = `${sent}\n\n`
      const front = sent ? this.sent + text : text
      // It is here to be changed, so it doesn't go by itself with an Enter from before.
      this.again = false
      this.el.value = rest.trim() === "" ? front : `${front}\n\n${rest}`
      fit()
      this.el.focus()
      this.el.setSelectionRange(front.length, front.length)
    })
  },
  destroyed() {
    this.sizes.disconnect()
  },
  // No answer comes any more. What was sent is still in the box, to look at.
  disconnected() {
    this.forget()
  },
  // What was sent in between went nowhere.
  reconnected() {
    this.forget()
  },
  forget() {
    this.sent = null
    this.again = false
    this.after = false
  },
}
