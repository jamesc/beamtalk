// Made-up projects, and the list that both versions share.
const RUNNING = [
  { name: "beamtalk-factory", path: "~/src/beamtalk-factory", version: "0.12.0", open: true },
  { name: "counterapp", path: "~/src/tries/counterapp", version: "0.11.0", differs: true },
]
const STOPPED = [
  { name: "exdura", path: "~/src/exdura", when: "yesterday" },
  { name: "chat-room", path: "~/src/beamtalk/examples/chat-room", when: "2 days ago" },
  { name: "sicp", path: "~/src/beamtalk/examples/sicp", when: "Friday" },
  { name: "agents", path: "~/src/beamtalk-agents", when: "last week" },
  { name: "ledger", path: "~/work/clients/a-rather-long-folder-name/2026/prototypes/ledger", when: "last week" },
  { name: "otp-tree", path: "~/src/beamtalk/examples/otp-tree", when: "3 weeks ago" },
  { name: "scratch", path: "~/scratch", when: "October" },
  { name: "bank", path: "~/src/beamtalk/examples/bank", when: "October" },
]
const state = new URLSearchParams(location.search).get("state") ?? "many"
let folded = true
let picked = 0

function el(tag, cls, text) {
  const e = document.createElement(tag)
  if (cls) e.className = cls
  if (text) e.textContent = text
  return e
}

function row(p, runs) {
  const li = el("li", "row")
  const failed = state === "failed" && p.name === "counterapp"
  const main = el("button", "main")
  main.tabIndex = -1
  main.append(el("span", "dot" + (failed ? " wrong" : runs ? " runs" : "")), el("span", "name", p.name), el("span", "path", p.path))
  const side = el("span", "side", runs ? p.version : p.when)
  if (p.open) side.textContent = "open · " + p.version
  if (p.differs) side.classList.add("amber")
  main.append(side)
  li.append(main)
  if (failed) {
    const more = el("div", "more")
    more.append(el("p", "bad", "Did not open: it runs Beamtalk 0.11.0, this app needs 0.12.0."))
    const acts = el("div", "acts")
    acts.append(el("button", "btn", "Open in the browser"), el("button", "link", "Stop and start again"), el("button", "link", "Show the log"))
    more.append(acts)
    li.append(more)
  } else {
    // What else one can do, only for the row that is picked.
    const more = el("div", "more acts")
    more.append(...(runs ? ["Stop", "Show the folder"] : ["Start without opening", "Show the folder", "Remove from the list"]).map((t) => el("button", "link", t)))
    if (p.differs) more.prepend(el("span", "mute", "Runs another version than this app."))
    more.hidden = true
    more.dataset.acts = ""
    li.append(more)
  }
  return li
}

function draw(box, query) {
  box.replaceChildren()
  const fits = (p) => (p.name + p.path).toLowerCase().includes(query.toLowerCase())
  const add = (title, list, runs) => {
    if (!list.length) return
    box.append(el("li", "group", title))
    box.append(...list.map((p) => row(p, runs)))
  }
  const stopped = STOPPED.filter(fits)
  const short = folded && !query
  add("Running", RUNNING.filter(fits), true)
  add(query ? "Stopped" : "Recent", short ? stopped.slice(0, 3) : stopped, false)
  if (short && stopped.length > 3) {
    const li = el("li")
    const more = el("button", "group", `› ${stopped.length - 3} more`)
    more.onclick = () => { folded = false; draw(box, query) }
    li.append(more)
    box.append(li)
  }
  if (!box.children.length) box.append(el("li", "group", "No project of this name. Open its folder instead."))
  pick(box, Math.min(picked, box.querySelectorAll(".row").length - 1))
}

function pick(box, i) {
  picked = Math.max(i, 0)
  box.querySelectorAll(".row").forEach((r, n) => {
    r.classList.toggle("on", n === picked)
    const acts = r.querySelector("[data-acts]")
    if (acts) acts.hidden = n !== picked || !box.dataset.acts
    if (n === picked) r.scrollIntoView({ block: "nearest" })
  })
}

// The field keeps the focus: letters search, the arrows pick, Enter opens, → shows what else there is.
function keys(field, box, open) {
  field.oninput = () => { picked = 0; draw(box, field.value) }
  field.onkeydown = (e) => {
    if (e.key === "ArrowDown") pick(box, Math.min(picked + 1, box.querySelectorAll(".row").length - 1))
    else if (e.key === "ArrowUp") pick(box, picked - 1)
    else if (e.key === "ArrowRight" && !field.value) { box.dataset.acts = "1"; pick(box, picked) }
    else if (e.key === "ArrowLeft" && !field.value) { delete box.dataset.acts; pick(box, picked) }
    else if (e.key === "Enter") open(box.querySelectorAll(".row")[picked])
    else return
    e.preventDefault()
  }
  if (new URLSearchParams(location.search).has("acts")) box.dataset.acts = "1"
  draw(box, "")
  field.focus()
}
