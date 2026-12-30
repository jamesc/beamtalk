// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The rules that say what looks broken on a web page (BT-7493). They know nothing of the
// IDE: what a page has of its own is given in `options`, so another project can use this
// file as it is (README.md beside it says how).
//
// Both functions run in the page. Playwright sends their text there, so each has to hold
// everything it uses. test_rules.js proves every rule with a fault put in on purpose.

// The rules by name, with what each one says about a finding.
const RULES = {
  marker: "a marker of the source is shown as text",
  "code-colour": "text that is not code has the colours of code",
  "first-line": "the first line has another colour than the rest",
  painted: "text is painted in another colour than its style says",
  "looks-like-link": "text in the colour of links that is no link",
  "hidden-link": "a link in a sentence that looks like the text around it",
  cut: "text is cut off",
  spill: "text runs out of its box",
  overlap: "two texts lie on each other",
  sideways: "the page scrolls sideways",
  column: "rows of a list that are nearly but not quite in line",
  contrast: "text is hard to read on its background",
  name: "a control without a name",
  focus: "one can't see that a control has the focus",
  console: "an error in the browser's console",
  request: "a request that failed",
}

/**
 * Look at the page as it is now. Answers `[{rule, why, element, text}]`; the elements are
 * kept in `window.__look`, in the same order, for the picture.
 *
 * options:
 *   code    selector of what holds code or a value and not prose, besides pre, code and fields
 *   status  selector of text that has the colour of links for another reason
 *   wide    selector of what may scroll sideways, besides pre and tables
 *   paint   names of the CSS highlights that colour code begin with this
 *   focus   false: don't try the focus
 */
function look(options) {
  const found = []
  const kept = (window.__look = [])
  const code = ["pre, code, samp, kbd, textarea, input, select, [contenteditable]", options.code]
    .filter(Boolean)
    .join(", ")
  const controls =
    "a[href], button, input:not([type=hidden]), select, textarea, summary, [role=button], [role=link], [role=tab], [tabindex='0']"

  const styles = new Map()
  const style = (el) => {
    if (!styles.has(el)) styles.set(el, getComputedStyle(el))
    return styles.get(el)
  }
  const describe = (el) => {
    const one = (e) =>
      e.tagName.toLowerCase() +
      (e.id ? "#" + e.id : "") +
      [...e.classList].map((c) => "." + c).join("")
    const parts = []
    for (let e = el; e && e !== document.body && parts.length < 3; e = e.parentElement) {
      parts.unshift(one(e))
      if (e.id) break
    }
    return parts.join(" > ") || "body"
  }
  const say = (rule, el, why, text = el.textContent) => {
    const short = (text ?? "").replace(/\s+/g, " ").trim().slice(0, 100)
    const element = describe(el)
    if (found.some((f) => f.rule === rule && f.element === element && f.text === short)) return
    found.push({ rule, why, element, text: short })
    kept.push(el)
  }

  // Only what a person can see: not what is folded, and not what is for a screen reader.
  const seen = new Map()
  const visible = (el) => {
    if (!seen.has(el)) {
      let is = el.checkVisibility({ visibilityProperty: true, opacityProperty: true })
      for (let e = el; is && e && e !== document.body; e = e.parentElement) {
        const { overflowX, clipPath } = style(e)
        const box = e.getBoundingClientRect()
        if (overflowX !== "visible" && (box.width <= 1 || box.height <= 1)) is = false
        if (clipPath === "inset(50%)") is = false
      }
      seen.set(el, is)
    }
    return seen.get(el)
  }

  // Any colour of CSS as [r, g, b, a], by letting the browser draw it.
  const canvas = Object.assign(document.createElement("canvas"), { width: 1, height: 1 })
  const pen = canvas.getContext("2d", { willReadFrequently: true })
  const colours = new Map()
  const rgba = (colour) => {
    if (!colours.has(colour)) {
      pen.clearRect(0, 0, 1, 1)
      pen.fillStyle = colour
      pen.fillRect(0, 0, 1, 1)
      const [r, g, b, a] = pen.getImageData(0, 0, 1, 1).data
      colours.set(colour, [r, g, b, a / 255])
    }
    return colours.get(colour)
  }
  const over = ([r, g, b, a], under) => {
    const mix = (x, y) => x * a + y * (1 - a)
    return [mix(r, under[0]), mix(g, under[1]), mix(b, under[2]), 1]
  }
  // What stands behind an element, or null if that can't be known (a picture, a gradient).
  const behind = (el) => {
    const layers = []
    for (let e = el; e; e = e.parentElement) {
      if (style(e).backgroundImage !== "none") return null
      const colour = rgba(style(e).backgroundColor)
      if (colour[3] > 0) layers.push(colour)
      if (colour[3] === 1) break
    }
    const dark = matchMedia("(prefers-color-scheme: dark)").matches
    const base = dark && style(document.documentElement).colorScheme.includes("dark") ? 18 : 255
    return layers.reduceRight((under, layer) => over(layer, under), [base, base, base, 1])
  }
  const light = ([r, g, b]) => {
    const [x, y, z] = [r, g, b].map((v) => {
      const c = v / 255
      return c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4
    })
    return 0.2126 * x + 0.7152 * y + 0.0722 * z
  }
  const ratio = (a, b) => {
    const [high, low] = [light(a), light(b)].sort((x, y) => y - x)
    return (high + 0.05) / (low + 0.05)
  }
  const colourful = (colour) => {
    const [r, g, b] = rgba(colour)
    return Math.max(r, g, b) - Math.min(r, g, b) > 60
  }

  // ── The texts of the page ─────────────────────────────────────────────────────────────
  const inline = (el) => /^(inline|contents)$/.test(style(el).display)
  const blockOf = (el) => {
    while (inline(el) && el.parentElement) el = el.parentElement
    return el
  }
  const texts = []
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT)
  while (walker.nextNode()) {
    const node = walker.currentNode
    const el = node.parentElement
    if (!node.data.trim() || el.closest("script, style, noscript, svg, option") || !visible(el))
      continue
    const range = document.createRange()
    range.selectNodeContents(node)
    const lines = [...range.getClientRects()].filter((r) => r.width > 0.5 && r.height > 0.5)
    if (lines.length) texts.push({ node, el, lines, block: blockOf(el), code: !!el.closest(code) })
  }
  const blocks = new Map()
  for (const text of texts) {
    if (!blocks.has(text.block)) blocks.set(text.block, [])
    blocks.get(text.block).push(text)
  }

  // ── Markers of the source ─────────────────────────────────────────────────────────────
  const MARKERS = [
    [/(^|[\s(])@(see|param|returns?|throws|deprecated|since|example)\b/, "a tag of a comment"],
    [/\*\*[^\s*]|[^\s*]\*\*(?!\*)/, "** of Markdown"],
    [/```/, "the fence of a code block"],
    [/\|\s*:?-{3,}:?\s*\|/, "the line of a Markdown table"],
    [/(^|\n)#{1,6} \S/, "# of a Markdown heading"],
    [/\]\((https?:|\/|#|\.)[^\s)]*\)/, "a Markdown link"],
    [/\{\s*"[\w$-]+"\s*:/, "JSON in a sentence"],
    [/&(amp|lt|gt|quot|nbsp|#\d+);/, "an HTML entity"],
    [/\[object \w+\]/, "a JavaScript object"],
  ]
  // These are wrong in code, too.
  const EVERYWHERE = [
    [/\u001b\[|\\(x1b|e|u001b|033)\[[\d;]*m|\[\d{1,2}(;\d{1,3})*m/i, "an escape code of a terminal"],
    [/\ufffd/, "the replacement character"],
  ]
  for (const [block, its] of blocks) {
    // A name in code between two words is one letter here, so that what is around it is
    // still one sentence.
    const prose = its.map((t) => (t.code ? "\u2022" : t.node.data)).join("")
    const hit = MARKERS.find(([marker]) => marker.test(prose))
    if (hit) say("marker", block, hit[1], prose.slice(Math.max(0, prose.search(hit[0]) - 20)))
  }
  for (const { el, node } of texts) {
    const hit = EVERYWHERE.find(([marker]) => marker.test(node.data))
    if (hit) say("marker", el, hit[1], node.data)
  }

  // Markdown, or YAML with its lists and comments, in the colours of a programming language.
  if (options.paint && CSS.highlights) {
    const markdown = (text) =>
      [/^#{1,6} \w/m, /^\s*[-*] (\[[ x]\] )?\w/m, /\*\*\S[^*\n]*\*\*/, /^\|.*\|$/m].filter((m) =>
        m.test(text),
      ).length > 1
    const painted = new Set()
    for (const [name, ranges] of CSS.highlights) {
      if (!name.startsWith(options.paint)) continue
      for (const range of ranges) {
        const el = range.startContainer.parentElement
        if (!el?.isConnected || !visible(el)) continue
        painted.add(el.closest("pre") ?? blockOf(el))
      }
    }
    for (const block of painted)
      if (markdown(block.textContent)) say("code-colour", block, "Markdown or YAML, coloured as another language")
  }

  // ── Colours ───────────────────────────────────────────────────────────────────────────
  for (const block of blocks.keys()) {
    const [all, first] = [style(block).color, getComputedStyle(block, "::first-line").color]
    if (first && all !== first) say("first-line", block, `${first} instead of ${all}`)
  }

  const links = new Set()
  for (const a of document.querySelectorAll("a[href], .link"))
    if (visible(a) && a.textContent.trim() && colourful(style(a).color)) links.add(style(a).color)
  for (const { el, node, code } of texts) {
    if (code || !links.has(style(el).color) || node.data.trim().length < 2) continue
    if (el.closest(controls + ", label")) continue
    if (options.status && el.closest(options.status)) continue
    say("looks-like-link", el, `has the links' colour, ${style(el).color}`)
  }
  for (const [block, its] of blocks) {
    for (const a of new Set(its.map((t) => t.el.closest("a[href]")).filter(Boolean))) {
      if (!block.contains(a) || a === block || !inline(a)) continue
      const around = its.filter((t) => !t.el.closest("a[href], button") && /\w{2}/.test(t.node.data))
      if (!around.length) continue
      const text = its.find((t) => a.contains(t.el)).el
      const marked = (e) =>
        style(e).textDecorationLine.includes("underline") ||
        rgba(style(e).backgroundColor)[3] > 0 ||
        parseFloat(style(e).borderBottomWidth) > 0
      let is = false
      for (let e = text; ; e = e.parentElement) {
        is ||= marked(e)
        if (e === a) break
      }
      const same = around.every((t) => style(t.el).color === style(text).color)
      if (!is && same) say("hidden-link", a, "the colour of the text beside it, and no line")
    }
  }

  const told = new Set()
  for (const { el, node } of texts) {
    const { color, fontSize, fontWeight, opacity } = style(el)
    const key = [color, fontSize, fontWeight, el.className, el.parentElement.className].join()
    if (told.has(key) || !/[\p{L}\p{N}]/u.test(node.data)) continue
    if (el.closest(":disabled, [aria-disabled=true], [aria-hidden=true]")) continue
    let faint = opacity < 1
    for (let e = el; e && !faint; e = e.parentElement) faint = style(e).opacity < 1
    const back = behind(el)
    if (faint || !back) continue
    told.add(key)
    const size = parseFloat(fontSize)
    const needs = size >= 24 || (size >= 18.66 && fontWeight >= 700) ? 3 : 4.5
    const has = ratio(over(rgba(color), back), back)
    if (has < needs - 0.05) say("contrast", el, `${has.toFixed(1)} to 1, and ${needs} is needed`)
  }

  // ── Places ────────────────────────────────────────────────────────────────────────────
  const scrolls = (value) => value === "auto" || value === "scroll"
  const hides = (value) => value === "hidden" || value === "clip"
  const boxed = (el) => {
    const { backgroundColor, borderRightWidth, borderRightStyle, borderBottomWidth, borderTopWidth } =
      style(el)
    const border =
      borderRightStyle !== "none" &&
      [borderRightWidth, borderBottomWidth, borderTopWidth].every((w) => parseFloat(w) > 0)
    return border || rgba(backgroundColor)[3] > 0
  }
  // How far the letters go. The rectangles of a text also have the spaces at the end of a
  // line, which hang out of the box where nobody sees them.
  const letters = (node) => {
    const range = document.createRange()
    const reach = { left: Infinity, right: -Infinity }
    for (const { index, 0: word } of node.data.matchAll(/\S+/g)) {
      range.setStart(node, index)
      range.setEnd(node, index + word.length)
      for (const r of range.getClientRects()) {
        reach.left = Math.min(reach.left, r.left)
        reach.right = Math.max(reach.right, r.right)
      }
    }
    return reach
  }
  for (const { el, node, lines } of texts) {
    let away = false // An absolute element is not cut by what is not its reference.
    let [across, down, box] = [true, true, true]
    const { left, right } = letters(node)
    const bottom = Math.max(...lines.map((l) => l.bottom))
    for (let e = el; e && e !== document.body && (across || down || box); e = e.parentElement) {
      const s = style(e)
      if (away && s.position === "static") continue
      away = s.position === "absolute"
      if (inline(e)) continue
      const r = e.getBoundingClientRect()
      if (r.width === 0 || r.height === 0) continue
      if (scrolls(s.overflowX)) across = box = false
      if (scrolls(s.overflowY)) down = box = false
      if (across && hides(s.overflowX) && (right > r.right + 2 || left < r.left - 2)) {
        across = box = false
        if (s.textOverflow === "ellipsis") {
          const shown = r.right - Math.max(left, r.left)
          const room = 3.5 * parseFloat(style(el).fontSize) * 0.6
          if (shown < room) say("cut", el, `only ${Math.round(shown)} px of it are left`)
        } else say("cut", el, `${Math.round(Math.max(right - r.right, r.left - left))} px are missing`)
      }
      if (down && hides(s.overflowY) && s.maskImage === "none" && s.webkitLineClamp === "none") {
        // A line that shows less than most of itself; the room above and below letters is free.
        const free = (l) => (l.height - parseFloat(style(el).fontSize)) / 2 + 2
        const line = lines.find((l) => l.top < r.bottom - 1 && l.bottom - free(l) > r.bottom)
        if (line) {
          down = box = false
          say("cut", el, "a line is cut through")
        }
      }
      if (box && boxed(e)) {
        box = false
        if (right > r.right + 2 || left < r.left - 2)
          say("spill", el, `${Math.round(Math.max(right - r.right, r.left - left))} px outside ${describe(e)}`)
        else if (bottom > r.bottom + 4)
          say("spill", el, `${Math.round(bottom - r.bottom)} px below ${describe(e)}`)
      }
      if (s.position === "fixed") break
    }
  }

  // The middle of each line of text, as wide as its letters are high.
  const middles = texts.flatMap(({ el, node, lines }) =>
    lines.map((l) => {
      const half = parseFloat(style(el).fontSize) * 0.32
      const y = (l.top + l.bottom) / 2
      return { el, node, left: l.left, right: l.right, top: y - half, bottom: y + half }
    }),
  )
  middles.sort((a, b) => a.top - b.top)
  // Whether one sees both at this place: what has a background hides what is below it.
  const bothSeen = (a, b, x, y) => {
    const at = document.elementsFromPoint(x, y)
    const has = (el) => at.indexOf(el)
    if (has(a) < 0 || has(b) < 0) return false
    const [top, below] = has(a) < has(b) ? [a, b] : [b, a]
    for (const el of at.slice(0, has(below)))
      if (!el.contains(below) && (rgba(style(el).backgroundColor)[3] > 0.5 || style(el).backgroundImage !== "none"))
        return false
    return top !== below
  }
  for (let i = 0; i < middles.length; i += 1) {
    const a = middles[i]
    for (let j = i + 1; j < middles.length && middles[j].top < a.bottom - 3; j += 1) {
      const b = middles[j]
      if (a.node === b.node || a.el === b.el) continue
      const wide = Math.min(a.right, b.right) - Math.max(a.left, b.left)
      if (wide < 3 || Math.min(a.bottom, b.bottom) - b.top < 3) continue
      // To see what is on top, the place has to be in the window.
      const where = a.el.getBoundingClientRect()
      const [x, y] = [Math.max(a.left, b.left) + wide / 2, (b.top + Math.min(a.bottom, b.bottom)) / 2]
      const old = []
      for (let e = a.el; e; e = e.parentElement) old.push([e, e.scrollTop, e.scrollLeft])
      if (y < 0 || y > innerHeight || !bothSeen(a.el, b.el, x, y))
        a.el.scrollIntoView({ block: "center", behavior: "instant" })
      const now = a.el.getBoundingClientRect()
      if (bothSeen(a.el, b.el, x + now.left - where.left, y + now.top - where.top))
        say("overlap", a.el, `lies on “${b.node.data.trim().slice(0, 40)}”`, a.node.data)
      for (const [e, top, left] of old) Object.assign(e, { scrollTop: top, scrollLeft: left })
    }
  }

  const root = document.scrollingElement
  const roomy = ["pre, table, textarea, :has(> table)", options.wide].filter(Boolean).join(", ")
  for (const el of document.querySelectorAll("*")) {
    const over = el === root ? el.scrollWidth - innerWidth : el.scrollWidth - el.clientWidth
    if (over < 2 || (el !== root && (!scrolls(style(el).overflowX) || !visible(el)))) continue
    if (el !== root && (el.clientWidth < innerWidth * 0.2 || el.closest(roomy))) continue
    // Lines that never break are meant to be scrolled.
    if (el !== root && /^(nowrap|pre)$/.test(style(el).whiteSpace)) continue
    const edge = el === root ? innerWidth : el.getBoundingClientRect().left + el.clientWidth
    const widest = [...el.querySelectorAll("*")]
      .filter((e) => visible(e) && e.getBoundingClientRect().right > edge + 1)
      .at(-1)
    say("sideways", widest ?? el, `${describe(el)} is ${over} px too narrow for it`)
  }

  // ── Columns ───────────────────────────────────────────────────────────────────────────
  // Where the texts of alike rows begin, by their place in the row.
  const placeIn = (row, el) => {
    const path = []
    for (let e = el; e !== row; e = e.parentElement)
      path.unshift(e.tagName + "." + [...e.classList].filter((c) => c !== "on").sort().join("."))
    return path.join(">")
  }
  const parents = new Map()
  for (const { el, block, lines } of texts) {
    // The first text of a block only: what follows a longer or shorter text begins anywhere.
    if (blocks.get(block)[0].el !== el) continue
    for (let row = el, n = 0; row.parentElement && n < 5; row = row.parentElement, n += 1) {
      const parent = row.parentElement
      if (parent.childElementCount < 3 || inline(row)) continue
      const key = row.tagName + "." + [...row.classList].filter((c) => c !== "on").sort().join(".")
      if (!parents.has(parent)) parents.set(parent, new Map())
      const kinds = parents.get(parent)
      const place = key + "|" + placeIn(row, el)
      if (!kinds.has(place)) kinds.set(place, new Map())
      if (!kinds.get(place).has(row)) kinds.get(place).set(row, { el, left: lines[0].left, right: lines[0].right })
    }
  }
  for (const kinds of parents.values()) {
    for (const rows of kinds.values()) {
      const all = [...rows.values()]
      if (all.length < 3) continue
      const aside = (key) => {
        const groups = Map.groupBy(all, (r) => Math.round(r[key]))
        const [most, its] = [...groups].sort((a, b) => b[1].length - a[1].length)[0]
        return { most, share: its.length / all.length }
      }
      const left = aside("left")
      if (left.share < 0.6 || aside("right").share >= 0.6) continue
      for (const { el, left: x } of all) {
        const off = Math.abs(x - left.most)
        if (off >= 1.5 && off <= 9) say("column", el, `${off.toFixed(1)} px beside the others`)
      }
    }
  }

  // ── Controls ──────────────────────────────────────────────────────────────────────────
  const spoken = (el) => {
    if (el.nodeType === 3) return el.data
    if (el.nodeType !== 1 || el.getAttribute("aria-hidden") === "true") return ""
    return el.getAttribute("aria-label") || el.alt || [...el.childNodes].map(spoken).join("") || el.title || ""
  }
  const nameOf = (el) => {
    const by = (el.getAttribute("aria-labelledby") ?? "").split(/\s+/).filter(Boolean)
    const labels = [...by.map((id) => document.getElementById(id)), ...(el.labels ?? [])]
    const field = /^(INPUT|SELECT|TEXTAREA)$/.test(el.tagName)
    const own = field ? el.getAttribute("aria-label") || el.title || el.placeholder : spoken(el)
    const button = /^(submit|reset|button)$/.test(el.type) ? el.value : ""
    return [...labels.map((l) => (l ? spoken(l) : "")), own, button].join("").trim()
  }
  const all = [...document.querySelectorAll(controls + ", [contenteditable=true]")]
  for (const el of all)
    if (el.checkVisibility() && !el.closest("[aria-hidden=true]") && !nameOf(el))
      say("name", el, "a screen reader has nothing to say for it", el.outerHTML)

  if (options.focus !== false) {
    // Its own look, and that of what is around it, as a box can show the focus for its field.
    const face = (el) => {
      const faces = []
      for (let e = el, n = 0; e && n < 4; e = e.parentElement, n += 1) {
        const s = getComputedStyle(e)
        const outline = s.outlineStyle === "none" || parseFloat(s.outlineWidth) === 0 ? "" : s.outline
        faces.push(outline, s.boxShadow, s.borderColor, s.backgroundColor, s.backgroundImage, s.textDecoration, s.opacity)
      }
      return faces.join("|")
    }
    const tried = new Set()
    const before = document.activeElement
    for (const el of all) {
      const kind = el.tagName + el.className + "|" + el.parentElement?.className
      if (tried.has(kind) || !visible(el) || el.disabled || el.tabIndex < 0) continue
      tried.add(kind)
      el.blur()
      const without = face(el)
      el.focus({ preventScroll: true, focusVisible: true })
      if (document.activeElement !== el) continue
      // Without this the browser takes it for a click, which has to show nothing.
      if (el.matches(":focus-visible") && face(el) === without) say("focus", el, "nothing changes with the focus")
      el.blur()
    }
    before?.focus?.({ preventScroll: true })
  }
  return found
}

/**
 * Whether the text in the window is painted as its style says. `picture` is a picture of the
 * window as base64. A browser can paint a colour that no style shows: a leftover of a CSS
 * highlight, or the first line of a block.
 */
async function lookAtPaint({ picture, code }) {
  const found = []
  const kept = (window.__look = [])
  const image = new Image()
  image.src = "data:image/png;base64," + picture
  await image.decode()
  const scale = image.width / innerWidth
  const canvas = Object.assign(document.createElement("canvas"), { width: image.width, height: image.height })
  const pen = canvas.getContext("2d", { willReadFrequently: true })
  pen.drawImage(image, 0, 0)
  const spot = document.createElement("canvas").getContext("2d", { willReadFrequently: true })
  const rgb = (colour) => {
    spot.clearRect(0, 0, 1, 1)
    spot.fillStyle = colour
    spot.fillRect(0, 0, 1, 1)
    return spot.getImageData(0, 0, 1, 1).data
  }
  const skip = ["pre, code, samp, kbd, textarea, input, select, svg, [contenteditable]", code].filter(Boolean).join(", ")

  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT)
  while (walker.nextNode()) {
    const node = walker.currentNode
    const el = node.parentElement
    if (!/[\p{L}\p{N}]{2}/u.test(node.data) || /\p{Extended_Pictographic}/u.test(node.data)) continue
    if (el.closest(skip) || !el.checkVisibility({ opacityProperty: true, visibilityProperty: true })) continue
    const range = document.createRange()
    range.selectNodeContents(node)
    for (const box of range.getClientRects()) {
      // What lies on a part of it, such as the bar a page scrolls under, has its own colours.
      const free = (y) => document.elementFromPoint(box.left + box.width / 2, y) === el
      if (box.width < 12 || box.left < 0 || box.top < 0 || box.right > innerWidth || box.bottom > innerHeight) continue
      if (![box.top + 1, box.top + box.height / 2, box.bottom - 1].every(free)) continue
      const [w, h] = [Math.floor(box.width * scale), Math.floor(box.height * scale)]
      const { data } = pen.getImageData(Math.round(box.left * scale), Math.round(box.top * scale), w, h)
      const [r, g, b] = rgb(getComputedStyle(el).color)
      // The colour that is there most is the background. A letter's edge is a mix of both.
      const count = new Map()
      for (let i = 0; i < data.length; i += 4) {
        const key = (data[i] << 16) | (data[i + 1] << 8) | data[i + 2]
        count.set(key, (count.get(key) ?? 0) + 1)
      }
      const [most] = [...count].sort((p, q) => q[1] - p[1])[0]
      const back = [most >> 16, (most >> 8) & 255, most & 255]
      const way = [r - back[0], g - back[1], b - back[2]]
      const length = Math.hypot(...way)
      if (length < 60) continue
      // The ink of about one letter at a time is added up, not judged by the pixel: where the
      // edges of letters are smoothed by red, green and blue apart, only the sum is the colour.
      const parts = Array.from({ length: Math.ceil(w / h) }, () => [0, 0, 0, 0])
      for (let i = 0; i < data.length; i += 4) {
        const off = [data[i] - back[0], data[i + 1] - back[1], data[i + 2] - back[2]]
        const far = Math.hypot(...off)
        if (far < length * 0.1) continue
        const part = parts[Math.floor(((i / 4) % w) / h)]
        for (const n of [0, 1, 2]) part[n] += off[n]
        if (far > length * 0.35) part[3] += 1
      }
      let [ink, wrong] = [0, 0]
      for (const [red, green, blue, n] of parts) {
        ink += n
        const along = (red * way[0] + green * way[1] + blue * way[2]) / length
        const aside = Math.sqrt(Math.max(0, red * red + green * green + blue * blue - along * along))
        // How far it would be from the colour if it were as strong as that.
        if (along <= 0 || (aside / along) * length > 38) wrong += n
      }
      if (ink > 20 && wrong / ink > 0.3) {
        found.push({
          rule: "painted",
          why: `${Math.round((100 * wrong) / ink)} % of its letters are not ${getComputedStyle(el).color}`,
          element: el.tagName.toLowerCase() + (el.id ? "#" + el.id : "") + [...el.classList].map((c) => "." + c).join(""),
          text: node.data.replace(/\s+/g, " ").trim().slice(0, 100),
        })
        kept.push(el)
        break
      }
    }
  }
  return found
}

module.exports = { RULES, look, lookAtPaint }
