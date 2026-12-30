#!/usr/bin/env node
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Opens the pages of a web program in Chromium and WebKit, at two widths, light and dark,
// looks at each with rules.js and writes a report with pictures (BT-7493). It knows
// nothing of the IDE; README.md says what a file of pages holds.
//
//   node look.js --pages FILE --url URL --out DIR
//        [--only NAME,NAME] [--browser NAME] [--width N] [--scheme light|dark] [--jobs N]
//
// Ends with 0 if nothing was found, 1 if something was or an exception is needed no more,
// and 2 if a page couldn't be looked at.

const fs = require("node:fs")
const path = require("node:path")
const { parseArgs } = require("node:util")
const { load } = require("./browsers")
const { RULES, look, lookAtPaint } = require("./rules")

const HEIGHT = { 1280: 800, 390: 844 }
const MOST_SCREENS = 6
// How long to wait for what a page has to show.
const PATIENCE = 20_000

async function lookAtAll({ pages, url, out, only, browsers, widths, schemes, jobs, log = () => {} }) {
  fs.mkdirSync(path.join(out, "pictures"), { recursive: true })
  const findings = new Map()
  const failed = []
  const used = new Set()
  // All that start are closed again, also when another doesn't: an open one keeps node running.
  const launched = await Promise.allSettled(browsers.map(async (kind) => load()[kind].launch()))
  const started = launched.filter((one) => one.value).map((one) => one.value)
  if (started.length < browsers.length) {
    await Promise.all(started.map((browser) => browser.close()))
    throw launched.find((one) => one.reason).reason
  }
  const views = browsers.flatMap((kind, n) =>
    widths.flatMap((width) => schemes.map((scheme) => ({ kind, browser: started[n], width, scheme }))),
  )
  try {
    for (const phase of pages.phases) {
      const chosen = phase.pages.filter((page) => !only || only.includes(page.name))
      if (!chosen.length) continue
      const prepare = async (step) => {
        if (!step) return
        const context = await started[0].newContext({ viewport: { width: 1280, height: 800 } })
        context.setDefaultTimeout(PATIENCE)
        await step({ page: await context.newPage(), url })
        await context.close()
      }
      try {
        await prepare(phase.before)
      } catch (error) {
        // Without it none of its pages shows what it should. Those of the other phases do.
        for (const page of chosen) failed.push({ page: page.name, why: `not prepared: ${firstLine(error)}` })
        continue
      }
      const work = chosen.flatMap((page) =>
        views.filter((v) => !page.widths || page.widths.includes(v.width)).map((view) => ({ page, view })),
      )
      const worker = async () => {
        for (let next = work.shift(); next; next = work.shift()) {
          const { page, view } = next
          const where = { page: page.name, browser: view.kind, width: view.width, scheme: view.scheme }
          try {
            await lookAt({ pages, page, view, where, url, out, findings, used })
          } catch (error) {
            failed.push({ ...where, why: firstLine(error) })
          }
          log(where)
        }
      }
      await Promise.all(Array.from({ length: jobs }, worker))
      await prepare(phase.after).catch((error) => failed.push({ page: "after the pages", why: firstLine(error) }))
    }
  } finally {
    await Promise.all(started.map((browser) => browser.close()))
  }
  const opened = pages.phases.flatMap((phase) => phase.pages).filter((page) => !only || only.includes(page.name))
  const rules = [...(pages.except ?? []), ...opened.flatMap((page) => page.except ?? [])]
  const all = !only && browsers.length === 2 && widths.length === 2 && schemes.length === 2
  // A page that couldn't be opened may be the one that needs an exception.
  return { findings: [...findings.values()], failed, unused: all && !failed.length ? rules.filter((r) => !used.has(r)) : [] }
}

const firstLine = (error) => String(error.message ?? error).split("\n")[0]

async function lookAt({ pages, page: what, view, where, url, out, findings, used }) {
  const context = await view.browser.newContext({
    viewport: { width: view.width, height: HEIGHT[view.width] ?? 800 },
    colorScheme: view.scheme,
    reducedMotion: "reduce",
    hasTouch: view.width < 600,
  })
  context.setDefaultTimeout(PATIENCE)
  const page = await context.newPage()
  const told = []
  page.on("console", (message) => {
    // A request that failed is told by itself below.
    if (message.type() === "error" && !/Failed to load resource/.test(message.text()))
      told.push({ rule: "console", why: "the console says", element: "", text: message.text() })
  })
  page.on("pageerror", (error) => told.push({ rule: "console", why: "an exception", element: "", text: String(error) }))
  const request = (r, why) => {
    const { pathname } = new URL(r.url())
    told.push({ rule: "request", why, element: "", text: `${r.method()} ${pathname}` })
  }
  page.on("requestfailed", (r) => {
    const why = r.failure()?.errorText ?? "failed"
    // Closing or leaving a page ends what it still loads.
    if (!/abort|cancel/i.test(why)) request(r, why)
  })
  page.on("response", (r) => r.status() >= 400 && request(r.request(), `answered ${r.status()}`))

  const name = [what.name, view.kind, view.width, view.scheme].join(".").replace(/[^\w.-]+/g, "-")
  const options = pages.options ?? {}
  try {
    await page.goto(new URL(what.path, url).href)
    await pages.ready?.(page)
    await what.open?.(page)
    await page.evaluate(() => document.fonts.ready.then(() => new Promise((r) => setTimeout(r, 150))))

    // The number of a finding is that of its element in the page, so none is left out before.
    const note = async (list, counts = () => true) => {
      for (const [n, finding] of list.entries())
        if (counts(finding))
          await keep({ page, finding, n, except: [...(pages.except ?? []), ...(what.except ?? [])], where, out, findings, used })
    }
    for (let screen = 1; screen <= MOST_SCREENS; screen += 1) {
      const take = () => page.screenshot({ animations: "disabled", caret: "hide" })
      const picture = await take()
      const file = screen === 1 ? name : `${name}.${screen}`
      fs.writeFileSync(path.join(out, "pictures", `${file}.png`), picture)
      const paint = (shot) => page.evaluate(lookAtPaint, { picture: shot.toString("base64"), code: options.code })
      // A page that changes between its picture and the look at it seems to have wrong
      // colours. So what a second picture doesn't show too isn't told.
      const first = await paint(picture)
      if (first.length) {
        const same = (a) => (b) => a.element === b.element && a.text === b.text
        const again = await paint(await take())
        await note(again, (finding) => first.some(same(finding)))
      }
      const moved = await page.evaluate((selector) => {
        const pane = selector ? document.querySelector(selector) : document.scrollingElement
        const from = pane?.scrollTop
        pane?.scrollBy({ top: pane.clientHeight * 0.9, behavior: "instant" })
        return pane ? pane.scrollTop > from + 4 : false
      }, what.scroll ?? pages.scroll)
      if (!moved) break
      await page.waitForTimeout(100)
    }
    await note(await page.evaluate(look, options))
    await note(told)
  } finally {
    await context.close()
  }
}

async function keep({ page, finding, n, except, where, out, findings, used }) {
  const inPage = finding.element !== ""
  for (const rule of except) {
    if (rule.rule !== finding.rule || (rule.text && !rule.text.test(finding.text))) continue
    if (rule.element) {
      if (!inPage) continue
      const inside = ([i, selector]) => !!window.__look[i].closest(selector)
      if (!(await page.evaluate(inside, [n, rule.element]))) continue
    }
    used.add(rule)
    return
  }
  // The same fault in every row, or on every page, is one finding.
  const kind = inPage ? finding.element.replace(/\.on\b/g, "").replace(/\d[\w-]*/g, "N") : finding.text
  const key = `${finding.rule} ${kind}`
  if (!findings.has(key)) {
    const { rule, element, why } = finding
    const one = { rule, element, why, texts: [], where: [], picture: null }
    findings.set(key, one)
    if (inPage) {
      const file = `finding-${String(findings.size).padStart(3, "0")}-${finding.rule}.png`
      const picture = await cutOut(page, n).catch(() => null)
      if (picture) {
        fs.writeFileSync(path.join(out, "pictures", file), picture)
        one.picture = file
      }
    }
  }
  const one = findings.get(key)
  if (one.texts.length < 5 && !one.texts.includes(finding.text)) one.texts.push(finding.text)
  if (!one.where.some((w) => Object.keys(where).every((k) => w[k] === where[k]))) one.where.push(where)
}

// The element with some of what is around it, and a red line around it.
async function cutOut(page, n) {
  const box = await page.evaluate((i) => {
    const el = window.__look[i]
    const box = () => el.getBoundingClientRect()
    if (box().top < 0 || box().bottom > innerHeight) el.scrollIntoView({ block: "center", behavior: "instant" })
    window.__outline = el.getAttribute("style")
    el.style.setProperty("outline", "2px solid red", "important")
    const { left, top, right, bottom } = box()
    return { left, top, right, bottom, width: innerWidth, height: innerHeight }
  }, n)
  try {
    const x = Math.min(Math.max(0, box.left - 60), box.width - 20)
    const y = Math.min(Math.max(0, box.top - 40), box.height - 20)
    const width = Math.max(20, Math.min(box.width, Math.max(box.right + 60, x + 320)) - x)
    const height = Math.max(20, Math.min(box.height, box.bottom + 40, y + 500) - y)
    return await page.screenshot({ clip: { x, y, width, height }, animations: "disabled" })
  } finally {
    await page.evaluate((i) => {
      const el = window.__look[i]
      if (window.__outline === null) el.removeAttribute("style")
      else el.setAttribute("style", window.__outline)
    }, n)
  }
}

function report({ findings, failed, unused }) {
  const code = (text) => "`" + text.replace(/`/g, "ˋ").replace(/\s+/g, " ") + "`"
  const of = (where, key) => [...new Set(where.map((w) => w[key]))]
  const lines = []
  const order = Object.keys(RULES)
  for (const f of [...findings].sort((a, b) => order.indexOf(a.rule) - order.indexOf(b.rule))) {
    const pages = of(f.where, "page")
    lines.push(
      `### ${RULES[f.rule]}`,
      "",
      `- What: ${f.element ? code(f.element) + ": " : ""}${code(f.why)}`,
      `- Text: ${f.texts.map(code).join(", ")}`,
      `- Pages: ${pages.slice(0, 8).join(", ")}${pages.length > 8 ? ` and ${pages.length - 8} more` : ""}`,
      `- In: ${of(f.where, "browser").join(", ")}, at ${of(f.where, "width").join(" and ")} pixels, ${of(f.where, "scheme").join(" and ")}`,
      ...(f.picture ? [`- Picture: ${code(f.picture)}`] : []),
      "",
    )
  }
  if (failed.length) {
    lines.push("### Pages that could not be looked at", "")
    for (const f of failed) lines.push(`- ${[f.page, f.browser, f.width, f.scheme].filter(Boolean).join(", ")}: ${code(f.why)}`)
    lines.push("")
  }
  if (unused.length) {
    lines.push("### Exceptions that nothing needs any more", "")
    for (const r of unused) lines.push(`- ${r.rule}, ${code(r.element ?? String(r.text))}: ${r.why}`)
    lines.push("")
  }
  return lines.join("\n")
}

async function main() {
  const text = { type: "string" }
  const { values } = parseArgs({
    options: { pages: text, url: text, out: text, only: text, browser: text, width: text, scheme: text, jobs: text },
  })
  if (!values.pages || !values.url || !values.out) throw new Error("--pages, --url and --out are needed")
  const list = (value, all) => (value ? value.split(",") : all)
  const pages = require(path.resolve(values.pages))
  const names = pages.phases.flatMap((phase) => phase.pages.map((page) => page.name))
  const only = list(values.only, null)
  const unknown = (only ?? []).filter((name) => !names.includes(name))
  if (unknown.length) throw new Error(`no page ${unknown.join(", ")}. There are: ${names.join(", ")}`)
  const jobs = Number(values.jobs ?? 4)
  if (!Number.isInteger(jobs) || jobs < 1) throw new Error("--jobs is a number from 1")
  const out = path.resolve(values.out)
  const began = Date.now()
  let count = 0
  const result = await lookAtAll({
    pages,
    url: values.url,
    out,
    only,
    browsers: list(values.browser, ["chromium", "webkit"]),
    widths: list(values.width, ["1280", "390"]).map(Number),
    schemes: list(values.scheme, ["light", "dark"]),
    jobs,
    log: () => (count += 1),
  })
  fs.writeFileSync(path.join(out, "findings.json"), JSON.stringify(result, null, 2))
  fs.writeFileSync(path.join(out, "report.md"), report(result))
  process.stdout.write(report(result))
  const seconds = Math.round((Date.now() - began) / 1000)
  console.log(`Looked ${count} times in ${seconds} s: ${result.findings.length} findings, ${result.failed.length} not opened.`)
  console.log(`Pictures: ${path.join(out, "pictures")}`)
  return result.failed.length ? 2 : result.findings.length + result.unused.length ? 1 : 0
}

module.exports = { lookAtAll, report }

if (require.main === module)
  main().then(
    (code) => (process.exitCode = code),
    (error) => {
      console.error(`look: ${error.stack}`)
      process.exitCode = 2
    },
  )
