// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// AgentBox — the box a question to the agent is written in (BT-7277). Enter sends and
// Shift-Enter makes a new line; on a touch device Enter makes a new line. The box
// grows with its text, and is emptied once the question was taken.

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
      // While the agent works there is no button to send with; the text stays.
      if (document.getElementById("agent-send")) this.el.form.requestSubmit()
    })
    this.handleEvent("agent_asked", () => {
      this.el.value = ""
      fit()
    })
  },
}
