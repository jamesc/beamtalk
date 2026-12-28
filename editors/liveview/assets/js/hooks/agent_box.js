// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// AgentBox — the box a question to the agent is written in (BT-7277). Enter sends and
// Shift-Enter makes a new line; on a touch device Enter makes a new line. The box
// grows with its text, and is emptied once the question was taken. A message that waits for
// the end of a turn comes back into it to be changed (BT-7342).

export const AgentBox = {
  mounted() {
    const touch = window.matchMedia("(pointer: coarse)")
    const fit = () => {
      this.el.style.height = "auto"
      this.el.style.height = `${this.el.scrollHeight}px`
    }
    this.el.addEventListener("input", fit)
    this.el.addEventListener("keydown", (event) => {
      if (event.key !== "Enter" || event.shiftKey || event.isComposing) return
      if (touch.matches && !event.ctrlKey && !event.metaKey) return
      event.preventDefault()
      this.el.form.requestSubmit()
    })
    let sent = ""
    this.el.form.addEventListener("submit", () => (sent = this.el.value))
    // Only what was sent goes: someone may have written on in the meantime.
    this.handleEvent("agent_asked", () => {
      if (this.el.value.startsWith(sent)) this.el.value = this.el.value.slice(sent.length)
      sent = ""
      fit()
    })
    // A waiting message to change. What was being written stays below it.
    this.handleEvent("agent_text", ({ text }) => {
      const end = text.length
      this.el.value = this.el.value.trim() === "" ? text : `${text}\n\n${this.el.value}`
      fit()
      this.el.focus()
      this.el.setSelectionRange(end, end)
    })
  },
}
