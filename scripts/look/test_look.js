// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// look.js against a small web program with known faults: what the browser reports, the
// exceptions, and one finding for the same fault on several pages.

const assert = require("node:assert/strict")
const { spawnSync } = require("node:child_process")
const fs = require("node:fs")
const http = require("node:http")
const os = require("node:os")
const path = require("node:path")
const { after, before, test } = require("node:test")
const { lookAtAll, report } = require("./look")

const html = (body) => `<!doctype html><html lang="en"><link rel="icon" href="data:,"><body>${body}</body></html>`
const PAGES = {
  "/fine": html("<h1>Fine</h1>"),
  "/errors": html(`<h1>Errors</h1><img alt="x" src="/gone.png"><script>console.error("it broke"); null.x</script>`),
  "/one": html(`<p class="note">@see One</p>`),
  "/two": html(`<p class="note">@see Two</p><p class="said">@see Three</p>`),
  "/long": html(`<div style="height:1500px">top</div><p id="low">## A heading</p>`),
}

let server, url, out
before(async () => {
  server = http.createServer((request, response) => {
    const body = PAGES[request.url]
    response.writeHead(body ? 200 : 404, { "content-type": "text/html" }).end(body)
  })
  await new Promise((ready) => server.listen(0, "127.0.0.1", ready))
  url = `http://127.0.0.1:${server.address().port}`
  out = fs.mkdtempSync(path.join(os.tmpdir(), "look-"))
})
after(() => {
  server.close()
  fs.rmSync(out, { recursive: true })
})

const lookAt = (names, more = {}, view = {}) =>
  lookAtAll({
    pages: { phases: [{ pages: names.map((name) => ({ name, path: `/${name}` })) }], ...more },
    url,
    out,
    browsers: ["chromium", "webkit"],
    widths: [1280, 390],
    schemes: ["light", "dark"],
    jobs: 4,
    ...view,
  })

test("a page without a fault gives nothing, and pictures of it", async () => {
  const { findings, failed } = await lookAt(["fine"])
  assert.deepEqual([findings, failed], [[], []])
  const pictures = fs.readdirSync(path.join(out, "pictures")).filter((name) => name.startsWith("fine."))
  assert.equal(pictures.length, 8)
})

test("errors in the console, exceptions and requests that fail are told", async () => {
  const { findings } = await lookAt(["errors"], {}, { widths: [1280], schemes: ["light"] })
  const told = findings.map((f) => `${f.rule}: ${f.texts[0]}`)
  assert.ok(told.includes("console: it broke"), told.join("\n"))
  assert.ok(told.includes("request: GET /gone.png"), told.join("\n"))
  // An exception, in the words of each browser.
  assert.equal(told.filter((t) => /^console: TypeError/.test(t)).length, 2, told.join("\n"))
  assert.equal(told.length, 4, told.join("\n"))
})

test("the same fault on two pages is one finding that names both, with a picture", async () => {
  const except = [{ rule: "marker", element: ".said", why: "a person's own words" }]
  const { findings, unused } = await lookAt(["one", "two"], { except })
  assert.equal(findings.length, 1)
  const [{ rule, where, texts, picture }] = findings
  assert.deepEqual([rule, where.length, texts.toSorted()], ["marker", 16, ["@see One", "@see Two"]])
  assert.ok(fs.statSync(path.join(out, "pictures", picture)).size > 0)
  assert.deepEqual(unused, [])
  const text = report({ findings, failed: [], unused })
  for (const word of ["p.note", "one", "two", "webkit", "390", "dark", picture]) assert.ok(text.includes(word), word)
})

test("an exception that nothing needs is told, and what is far down is seen", async () => {
  const except = [{ rule: "contrast", element: ".gone", why: "it was here once" }]
  const { findings, unused } = await lookAt(["long"], { except })
  assert.deepEqual(findings.map((f) => f.element), ["p#low"])
  assert.deepEqual(unused, except)
})

test("a page that can't be opened is told and doesn't end the rest", async () => {
  const pages = [
    { name: "never", path: "/fine", open: () => Promise.reject(new Error("no such button")) },
    { name: "one", path: "/one" },
  ]
  const only = await lookAt([], { phases: [{ pages }] }, { widths: [390], schemes: ["dark"] })
  assert.equal(only.findings.length, 1)
  assert.deepEqual(only.failed.map((f) => [f.page, f.why]), [["never", "no such button"], ["never", "no such button"]])

  // The page that didn't open may be the one that needs the exception.
  const except = [{ rule: "contrast", element: ".there", why: "only the first page has it" }]
  const { failed, unused } = await lookAt([], { except, phases: [{ pages }] })
  assert.equal(failed.length, 8)
  assert.deepEqual(unused, [])
})

test("a browser that doesn't start ends the run, and the other one with it", () => {
  const pages = path.join(out, "pages.js")
  fs.writeFileSync(pages, `module.exports = { phases: [{ pages: [{ name: "fine", path: "/fine" }] }] }`)
  const run = (...more) =>
    spawnSync(process.execPath, [path.join(__dirname, "look.js"), "--pages", pages, "--url", url, "--out", out, ...more], {
      timeout: 30_000,
      encoding: "utf8",
    })
  assert.equal(run("--browser", "chromium,nosuch").status, 2)
  assert.match(run("--jobs", "none").stderr, /--jobs is a number/)
})

test("what a page says can't mention anybody in the report", () => {
  const where = [{ page: "one", browser: "webkit", width: 390, scheme: "dark" }]
  const finding = { rule: "overlap", element: "p", why: "lies on “@see”", texts: ["@param"], where, picture: null }
  assert.doesNotMatch(report({ findings: [finding], failed: [], unused: [] }).replace(/`[^`]*`/g, ""), /@/)
})

test("a colour that is wrong for a moment only isn't told, and one that stays is", async () => {
  // The highlight goes a moment after the first picture, as a page does that still changes.
  const paint = (more) => async (page) => {
    await page.evaluate(() => {
      const range = document.createRange()
      range.selectNodeContents(document.querySelector("h1"))
      document.head.append(Object.assign(document.createElement("style"), { textContent: "::highlight(x) { color: #e07000 }" }))
      CSS.highlights.set("x", new Highlight(range))
    })
    more?.(page)
  }
  const goes = (page) => {
    const take = page.screenshot.bind(page)
    page.screenshot = async (options) => {
      const picture = await take(options)
      await page.evaluate(() => CSS.highlights.clear())
      return picture
    }
  }
  const pages = [
    { name: "goes", path: "/fine", open: paint(goes) },
    { name: "stays", path: "/fine", open: paint() },
  ]
  const { findings } = await lookAt([], { phases: [{ pages }] }, { widths: [1280], schemes: ["light"] })
  assert.deepEqual(findings.map((f) => [f.rule, f.where.map((w) => w.page)]), [["painted", ["stays", "stays"]]])
})
