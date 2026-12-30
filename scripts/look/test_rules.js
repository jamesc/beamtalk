// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Every rule of rules.js is proven with a fault put in on purpose, beside the same thing
// without the fault, which must give nothing. In both browsers: `node --test test_rules.js`.

const assert = require("node:assert/strict")
const { after, before, describe, test } = require("node:test")
const { load } = require("./browsers")
const { RULES, look, lookAtPaint } = require("./rules")

const STYLE = `
  body { margin: 20px; font: 14px/1.5 sans-serif; color: #17191c; background: #fff }
  a, .link { color: #8a4b00 } .box { width: 200px; border: 1px solid #ccc }
  button { border: 1px solid #333; background: #fff; color: #17191c } :focus-visible { outline: 2px solid #8a4b00 }
  ul { list-style: none; padding: 0 }`

// [rule, what it is, the page with the fault, the same page without it, options]
const FAULTS = [
  ["marker", "@see (found by the owner, 2026-12-30)", "<p>@see Value (for data)</p>", "<h4>See also</h4><p>Value: for data. Mail me@see.org</p>"],
  ["marker", "** of Markdown", "<p>This is **important** now</p>", "<p>This is <b>important</b>, 2 ** 3 too</p>"],
  ["marker", "** around a name in code", "<p>Use **<code>Actor</code>** here</p>", "<p>Use <code>a ** b</code> here</p>"],
  ["marker", "a fence", "<p>```beamtalk</p>", "<pre>```beamtalk</pre>"],
  ["marker", "the line of a table", "<p>| A | B | |---|---|</p>", "<p>A | B -- C</p>"],
  ["marker", "JSON in a sentence", `<p>Refused: {"code": 3}</p>`, `<p>Refused: <code>{"code": 3}</code>, {3}</p>`],
  ["marker", "an escape code, in code too", "<pre>\u001b[31mred\u001b[0m</pre>", "<pre>list[0]</pre>"],
  ["marker", "the replacement character", "<pre>caf\ufffd</pre>", "<pre>café</pre>"],
  [
    "code-colour",
    "Markdown coloured as Beamtalk (found by the owner, 2026-12-30)",
    `<pre id="c">## Logger\n\n- [ ] Add it\n- **now**</pre>${paint("bt-keyword")}`,
    `<pre id="c">Logger add: "it" - 3\n  ^ self</pre>${paint("bt-keyword")}`,
    { paint: "bt-" },
  ],
  ["first-line", "a first line in orange", "<style>p::first-line { color: #c60 }</style><p>One<br>two</p>", "<p>One<br>two</p>"],
  [
    "looks-like-link",
    "a word in the links' colour",
    `<p><a href="#">Go</a></p><p>and <span class="link">this one</span></p>`,
    `<p><a href="#">Go</a></p><p>and <span>this one</span> <span class="link warn">careful</span></p>`,
    { status: ".warn" },
  ],
  [
    "hidden-link",
    "a link as the text around it",
    `<p>Read <a href="#" style="color:inherit;text-decoration:none">the guide</a> first</p>`,
    `<p>Read <a href="#" style="color:inherit">the guide</a> first</p><nav><a href="#" style="color:inherit;text-decoration:none">Home</a></nav>`,
  ],
  [
    "cut",
    "a long name without an ellipsis",
    `<div class="box" style="overflow:hidden;white-space:nowrap">A name that is far too long for this small box</div>`,
    `<div class="box" style="overflow:hidden;white-space:nowrap;text-overflow:ellipsis">A name that is far too long for this small box</div>
     <div class="box" style="overflow:auto;white-space:nowrap">A name that is far too long for this small box</div>`,
  ],
  [
    "cut",
    "a column that leaves two letters",
    `<div style="width:14px;overflow:hidden;white-space:nowrap;text-overflow:ellipsis">someone@example.org</div>`,
    `<div style="width:90px;overflow:hidden;white-space:nowrap;text-overflow:ellipsis">someone@example.org</div>`,
  ],
  [
    "cut",
    "a line cut through the middle",
    `<div class="box" style="overflow:hidden;height:30px">Two lines of text stand in here, and the box is too low</div>`,
    `<div class="box" style="overflow:hidden;height:42px">Two lines of text stand in here, and the box fits</div>`,
  ],
  [
    "spill",
    "a word wider than its box",
    `<div class="box">averylongnameofarepositorywithoutasinglespace</div>`,
    `<div class="box" style="overflow-wrap:anywhere">averylongnameofarepositorywithoutasinglespace</div>
     <div class="box" style="white-space:pre-wrap">willow approve            ${" ".repeat(30)}# pushes</div>`,
  ],
  [
    "overlap",
    "a label on another one",
    `<div style="position:relative;height:40px"><b style="position:absolute;left:0">Passed 12</b><i style="position:absolute;left:30px;top:4px">Failed 3</i></div>`,
    `<div style="position:relative;height:40px"><b style="position:absolute;left:0">Passed 12</b><i style="position:absolute;left:30px;top:4px;background:#fff">Failed 3</i></div>`,
  ],
  [
    "overlap",
    "one far down in a pane that scrolls",
    `<div style="height:100px;overflow:auto"><div style="height:2000px"></div><div style="position:relative;height:40px"><b style="position:absolute">Passed 12</b><i style="position:absolute;left:30px">Failed 3</i></div></div>`,
    `<div style="height:100px;overflow:auto"><div style="height:2000px"></div><b>Passed 12</b> <i>Failed 3</i></div>`,
  ],
  ["sideways", "a page wider than the window", `<div style="width:3000px">wide</div>`, `<pre style="overflow:auto">${"wide ".repeat(400)}</pre>`],
  [
    "sideways",
    "a pane that scrolls sideways",
    `<main style="overflow-y:auto;height:200px"><div style="width:3000px">wide</div></main>`,
    `<main style="overflow-y:auto;height:200px"><div>not wide</div></main>`,
  ],
  [
    "column",
    "sub-stages out of line (found by the owner, 2026-12-29)",
    list([0, 0, 4, 0]),
    list([0, 0, 0, 0]) + list([0, 14, 14, 28]),
  ],
  ["contrast", "grey on white", `<p style="color:#aaa">Hard to read</p>`, `<p style="color:#666">Easy</p><p style="color:#fff;background:#222">Easy</p>`],
  ["name", "a button with only a picture", `<button><svg width="9" height="9"></svg></button>`, `<button aria-label="Close"><svg width="9" height="9"></svg></button><label>Name <input></label>`],
  [
    "focus",
    "a button that hides the focus",
    `<button style="outline:none">Go</button>`,
    `<button>Go</button><style>.f:focus-within { border-color: #06c } input { outline: none }</style><div class="box f"><input aria-label="n"></div>`,
  ],
]

function paint(name) {
  return `<script>{ const r = document.createRange(); r.selectNodeContents(document.getElementById("c"));
    CSS.highlights.set("${name}", new Highlight(r)) }</script>`
}

function list(insets) {
  const rows = insets.map((px, n) => `<li style="padding-left:${px}px"><span>${"Stage ".repeat(n + 1)}</span></li>`)
  return `<ul>${rows.join("")}</ul>`
}

for (const kind of ["chromium", "webkit"]) {
  describe(kind, () => {
    let browser, page
    before(async () => {
      browser = await load()[kind].launch()
      page = await browser.newPage({ viewport: { width: 800, height: 600 } })
    })
    after(() => browser?.close())

    const see = async (body, options = {}) => {
      await page.setContent(`<!doctype html><html lang="en"><style>${STYLE}</style><body>${body}</body></html>`)
      return page.evaluate(look, options)
    }

    for (const [rule, what, fault, fine, options] of FAULTS)
      test(`${rule}: ${what}`, async () => {
        assert.deepEqual([...new Set((await see(fault, options)).map((f) => f.rule))], [rule])
        assert.deepEqual(await see(fine, options), [])
      })

    // What the style says is right here, so only the picture shows it.
    test("painted: the first line after a line of steps in orange (found by the owner, 2026-12-28)", async () => {
      const painted = async (body) => {
        await see(body)
        // WebKit paints a new highlight a frame later.
        await page.evaluate(() => new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r))))
        const picture = (await page.screenshot()).toString("base64")
        return (await page.evaluate(lookAtPaint, { picture })).map((f) => f.text)
      }
      const text = `<p id="c">I looked at the class</p><p>and found this</p>`
      const orange = `<style>::highlight(bt-global) { color: #e07000 }</style>${paint("bt-global")}`
      assert.deepEqual(await painted(text + orange), ["I looked at the class"])
      assert.deepEqual(await painted(text), [])
      assert.deepEqual(await painted(`<div style="background:#15171a;color:#eceef0">${text}</div>`), [])
      const bar = `<div style="position:fixed;top:0;left:0;right:0;height:25px;background:#1c2a45"></div>`
      const under = `<body style="margin:14px;background:#15171a;color:#eceef0">${text}${bar}`
      assert.deepEqual(await painted(under), [])
    })
  })
}

test("every rule about the page has a fault of its own", () => {
  const proven = new Set([...FAULTS.map(([rule]) => rule), "painted"])
  // look.js finds these two; test_look.js has them.
  const others = ["console", "request"]
  assert.deepEqual(Object.keys(RULES).filter((rule) => !proven.has(rule)), others)
})
