# A look at the pages, by rules

`look.js` opens the pages of a web program in Chromium and WebKit, at 1280 and 390 pixels,
light and dark. The rules in `rules.js` say what looks broken: text that is cut off, a marker
of the source shown as text, a colour that the style doesn't ask for, and so on. Each finding
names the page, the element, the browser and the width, and has a cut-out picture.

For the IDE:

```bash
just build
just look-check                    # every page
just look-check class talk         # only these
just look-check --no-build class --browser webkit --width 390 --scheme dark
```

The report, the findings as JSON and all pictures are in `target/look/report`. `--keep` leaves
the IDE running until Enter, to look at it oneself. It ends with 0 if nothing was found, 1 if
something was or an exception is needed no more, 2 if a page couldn't be looked at, and 3 if it
didn't come that far.

The nightly runs the same and keeps one issue, "How the IDE looks: findings"
(`.github/workflows/look-check.yml`). It never runs on a pull request.

## The files

| File | What |
|------|------|
| `rules.js` | The rules. They know nothing of the IDE. |
| `look.js` | Opens the pages, collects the findings, writes the report. Knows nothing of the IDE either. |
| `browsers.js` | Finds Playwright: in the folder `$LOOK_PLAYWRIGHT`, else as Node does. |
| `test_rules.js`, `test_look.js` | `just test-look-rules`. Each rule has a fault put in on purpose, which it has to report, and something fine that looks much like it, which it must not. |
| `editors/liveview/look/pages.js` | The IDE's pages and exceptions |
| `editors/liveview/look/conversation.json` | What the agent says and does. The tests' stand-in for Claude Code plays it. |
| `editors/liveview/look/look_check.py` | `just look-check`: fetches beamtalk-willow, starts a workspace for it without its application, starts the IDE, runs `look.js`, and ends both |

## A file of pages

```js
module.exports = {
  options: { code: ".mono", paint: "bt-" }, // see `look` in rules.js
  scroll: ".page", // what scrolls, if it isn't the window
  async ready(tab) {}, // waits until a page is there
  except: [{ rule: "focus", element: ".dialog input", why: "the caret shows it" }],
  phases: [
    {
      async before({ page, url }) {}, // brings the program into the state its pages show
      pages: [
        { name: "home", path: "/" },
        { name: "menu", path: "/", widths: [390], async open(tab) {}, scroll: ".menu", except: [] },
      ],
      async after({ page, url }) {},
    },
  ],
}
```

An exception names the rule and an element, a pattern for the text, or both, and says why it is
right as it is. A full run reports the exceptions that nothing needs any more like a finding.

`open` also waits for what only the right page shows, such as its heading. Otherwise a page that
says "not found" is looked at in its place, and nobody notices.

## A new rule

Write the fault into `test_rules.js` first, together with the nearest thing that is fine. Then
run it on every page of the IDE and look at the pictures of what it reports. A rule that is
often wrong is worse than none, as nobody reads its report: leave it out, or make it narrower.

## Another project

beamtalk-willow is to use the rules without a copy (BT-7496). `rules.js`, `look.js` and
`browsers.js` need nothing but Node and Playwright, so its workflow can check out this one
folder and give it a file of pages of its own:

```yaml
- uses: actions/checkout@v7
  with:
    repository: jamesc/beamtalk
    path: beamtalk
    sparse-checkout: scripts/look
```

```bash
LOOK_PLAYWRIGHT=<folder with node_modules/playwright> \
  node beamtalk/scripts/look/look.js --pages look/pages.js --url http://localhost:8080 --out look-report
```

It then has the newest rules every night. With `ref:` it stays at one commit.

## What this WebKit is not

The desktop app shows the IDE in the web view of macOS (WKWebView). Playwright's WebKit is the
same engine, built by Playwright for Linux, and finds what the engine does differently from
Chromium. It differs from the Mac's in this:

- It is a build of WebKit's newest source. The Mac has the version that came with its macOS.
- Letters are drawn by other libraries, and the system's font isn't San Francisco. So the width
  of a text, and where a line breaks, can differ by a little.
- Scroll bars take up room, and there is no trackpad.
- It lacks what the app adds: its window, its menus and its scripts.
- Tab reaches links, which on a Mac depends on a setting.

A look at the app itself on a Mac stays worth while before a release.
