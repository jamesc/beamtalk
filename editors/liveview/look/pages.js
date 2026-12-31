// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The pages of the IDE that `just look-check` opens, with a clone of beamtalk-willow as the
// project (scripts/look/README.md says what this file holds). What the agent says stands in
// conversation.json: the tests' stand-in for Claude Code plays it.

const recorded = require("./conversation.json")

const page = (name, path, more = {}) => ({ name, path, ...more })
const press = (selector, shows) => async (tab) => {
  await tab.locator(selector).first().click()
  await tab.locator(shows).first().waitFor()
}

// A page of something the project or the library has. If that has another name now, the page
// is told as one that couldn't be looked at, and not looked at as a page that says "not found".
const about = (name, path, heading, more = {}) =>
  page(name, path, {
    ...more,
    async open(tab) {
      await tab.locator(".page h1", { hasText: heading }).first().waitFor()
      // A name that is gone still has a heading, and below it what is wrong.
      const trouble = tab.locator(".page .trouble, .page .bad")
      if (await trouble.count()) throw new Error(await trouble.first().innerText())
      await more.open?.(tab)
    },
  })

// Each question of the recording. The last one waits for an answer.
const [QUESTION, TRY, ISSUE, LONGER] = Object.keys(recorded)

async function ask(tab, question) {
  const asked = tab.locator(".question", { hasText: question })
  if (await asked.count()) return
  const box = tab.locator("#agent-in")
  if (!(await box.isVisible())) await tab.locator("#print-form .which button", { hasText: "Ask" }).click()
  await box.fill(question)
  await box.press("Enter")
  await asked.last().waitFor({ timeout: 60_000 })
}
const idle = (tab) => tab.locator("#agent-stop").waitFor({ state: "hidden", timeout: 60_000 })

async function run(tab, code) {
  const box = tab.locator("#work-cm .cm-content")
  // On a phone the Workspace starts folded.
  const folded = tab.locator('.fold[aria-controls="work-in"][aria-expanded="false"]')
  if (await folded.count()) await folded.click()
  const before = await tab.locator(".entry").count()
  await box.fill(code)
  await box.press("Control+Enter")
  await tab.locator(".entry").nth(before).locator(".value, .bad").first().waitFor({ timeout: 60_000 })
}

// The panel with what was run and said, alone in the window and at its end.
const TALK = "/next?page=closed"

module.exports = {
  options: {
    // Names, values and paths of the project are in this font.
    code: ".mono, .bt-code, .cm-editor, .given",
    paint: "bt-",
  },
  scroll: ".page",

  async ready(tab) {
    await tab.locator("#next.phx-connected").or(tab.locator(".phx-connected #next")).first().waitFor()
    await tab.getByText("Connecting…").waitFor({ state: "detached" })
    // The IDE reads the project's tests after the page has come (next/test_files.ex).
    const reading = /The project.s tests (aren.t (read|counted) yet|are being read)/
    await tab.waitForFunction((r) => !new RegExp(r).test(document.body.innerText), reading.source)
  },

  // What the rules report and what is right all the same.
  except: [
    {
      rule: "focus",
      element: ".dialog #find-in",
      why: "the dialog has this one field, it opens with the focus in it, and the caret shows it",
    },
  ],

  phases: [
    {
      async before({ page: tab, url }) {
        await tab.goto(new URL("/next", url).href)
        await tab.locator(".phx-connected #work-cm .cm-content").waitFor({ timeout: 60_000 })
        await run(tab, "names := #{#first => \"Willow Run\", #second => #(1, 2, 3)}")
        await run(tab, "\"two\nlines of a String\"")
        await run(tab, "3 + nil")
        await run(tab, "Object subclass: LookProbe\n  answer => 41\n")
        await ask(tab, QUESTION)
        await idle(tab)
        if (!(await tab.locator(".question", { hasText: TRY }).count())) {
          await ask(tab, TRY)
          await tab.getByRole("button", { name: "Allow once" }).click()
        }
        await idle(tab)
        await ask(tab, ISSUE)
        await idle(tab)
        await ask(tab, "error You've hit your limit · resets 3pm (Europe/Berlin)")
        await idle(tab)
        await ask(tab, "hang on, look at a.bt")
        if (await tab.locator("#agent-stop").isVisible()) await tab.locator("#agent-stop").click()
        await idle(tab)
      },
      pages: [
        page("home", "/next"),
        page("list", "/next", { widths: [390], open: press("button.phone", ".list"), scroll: ".list" }),
        page("find", "/next", {
          async open(tab) {
            await tab.locator("#find-open").click()
            await tab.locator(".dialog input").fill("task")
            await tab.locator(".hit").first().waitFor()
          },
          scroll: ".dialog",
        }),
        about("package", "/next/package/agents", "agents"),
        about("text", "/next/text/README.md", "README.md"),
        about("class", "/next/code/Task", "Task"),
        about("class-of-the-library", "/next/code/Actor", "Actor"),
        about("protocol", "/next/code/Programs", "Programs"),
        about("test-class", "/next/code/TaskTest", "TaskTest", {
          open: (tab) => tab.locator("#run-class").waitFor(),
        }),
        page("no-class", "/next/code/NoSuchClass"),
        about("method", "/next/code/Collection/instance/inject%3Ainto%3A", "Collection", {
          open: (tab) => tab.locator("#open-method").waitFor(),
        }),
        about("method-edit", "/next/code/LookProbe/instance/answer", "LookProbe", {
          open: press("#open-method button:has-text('Edit')", "#open-method .cm-content"),
        }),
        page("new-class", "/next", {
          async open(tab) {
            if (await tab.locator("button.phone").isVisible()) await tab.locator("button.phone").click()
            await tab.locator("button.link", { hasText: "New class" }).first().click()
            await tab.getByRole("heading", { name: "New class" }).waitFor({ state: "attached" })
          },
        }),
        about("alias", "/next/alias/TaskPhase", "TaskPhase"),
        about("uses", "/next/uses/ended%3A", "ended:", {
          open: (tab) => tab.locator(".page a", { hasText: "LocalPrograms" }).first().waitFor(),
        }),
        about("erlang", "/next/erlang/Subprocess", "beamtalk_subprocess"),
        page("objects", "/next/objects"),
        page("processes", "/next/processes"),
        page("transcript", "/next/transcript"),
        page("changes", "/next/changes"),
        about("tests", "/next/tests", "Tests", {
          open: (tab) => tab.locator(".page [role=status]", { hasText: /\d+ test class/ }).first().waitFor(),
        }),
        about("tests-of-a-class", "/next/tests/TaskTest", "TaskTest", {
          open: (tab) => tab.locator(".page a", { hasText: "Open the code" }).waitFor(),
        }),
        page("talk", TALK, { scroll: "#work-log" }),
        page("talk-folded", TALK, {
          scroll: "#work-log",
          async open(tab) {
            await tab.waitForTimeout(700)
            await tab.evaluate(() => (document.getElementById("work-log").scrollTop = 0))
          },
        }),
        page("talk-from-the-start", TALK, {
          scroll: "#work-log",
          async open(tab) {
            // The page colours the code first, also what is folded: WebKit then paints
            // those colours on the next text that shows, and unfolding doesn't mend it.
            await tab.waitForTimeout(700)
            // The steps and whatever else is folded unfolded, as a person reads them.
            for (const more of await tab.locator("#work-log .more button, #work-log .more").all())
              if (await more.isVisible()) await more.click()
            await tab.evaluate(() => {
              for (const steps of document.querySelectorAll("#work-log details")) steps.open = true
              document.getElementById("work-log").scrollTop = 0
            })
          },
        }),
        page("agent-model", TALK, {
          async open(tab) {
            await tab.locator("#print-form .which button", { hasText: "Ask" }).click()
            await tab.locator("#agent-choice summary").click()
          },
          scroll: "#work-log",
        }),
        page("agent-older", TALK, { open: press("#agent-to-older", "#agent-older"), scroll: "#agent-older" }),
      ],
    },
    {
      async before({ page: tab, url }) {
        await tab.goto(new URL("/next", url).href)
        await ask(tab, LONGER)
        await tab.getByRole("button", { name: "Allow once" }).waitFor()
        // And one more message, which waits below the question.
        if (await tab.locator(".next-up li").count()) return
        await tab.locator("#agent-in").fill("And say in the log why it ended")
        await tab.locator("#agent-in").press("Enter")
        await tab.locator(".next-up li").first().waitFor()
      },
      async after({ page: tab, url }) {
        await tab.goto(new URL("/next", url).href)
        await tab.getByRole("button", { name: "Don’t" }).click()
        await idle(tab)
      },
      pages: [
        page("agent-asks", TALK, { scroll: "#work-log" }),
        page("agent-asks-beside-code", "/next/code/Task", { scroll: "#work-log" }),
      ],
    },
    {
      // Last, as each of these windows runs code that the others would list.
      pages: [
        page("object", "/next", {
          async open(tab) {
            await run(tab, "point := #{#name => \"Willow Run\", #sizes => #(1, 2, 3), #at => DateTime now}")
            await tab.locator(".entry .value a").last().click()
            await tab.locator(".body.objects h1").waitFor()
          },
        }),
      ],
    },
  ],
}
