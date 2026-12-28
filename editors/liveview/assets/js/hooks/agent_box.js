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
    // One at a time: until the server has answered, the box still holds what was sent, and
    // sending again would send it twice. What was written on by then goes afterwards.
    this.sent = null
    this.again = false
    this.el.form.addEventListener("submit", (event) => {
      const empty = this.el.value.trim() === ""
      if (this.sent === null && !empty) {
        this.sent = this.el.value
        return
      }
      if (!empty) this.again = true
      event.preventDefault()
      event.stopPropagation()
    })
    // Only what was sent goes: someone may have written on in the meantime.
    this.handleEvent("agent_asked", () => {
      const { sent, again } = this
      this.forget()
      if (sent && this.el.value.startsWith(sent)) this.el.value = this.el.value.slice(sent.length)
      fit()
      if (again && this.el.value.trim() !== "") this.el.form.requestSubmit()
    })
    this.handleEvent("agent_not_asked", () => this.forget())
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
  },
}
