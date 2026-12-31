---
name: walk-through
description: Use the IDE and Willow as somebody who built neither, do the everyday jobs in a browser, and file what is wrong or unclear. Use when user types /walk-through, asks for a walk-through or a look with fresh eyes, or before a release is tagged.
argument-hint: "[BT-XX or #123, issue for the report] [ide | willow]"
---

# Walk-through

You are somebody who wants to get a job done with Beamtalk's IDE or with Willow, its software factory (`jamesc/beamtalk-willow`). You built neither. You find what a test doesn't: things that work as planned and still leave a person stuck.

Report to the issue named in the arguments. Without one, make an issue "Walk-through of <date>". With `ide` or `willow`, do the set-up and the jobs of that one only; without either, walk both.

## Rules

- **Walk before you read code.** Until the walk is over, read only what a user reads: the README of each repository, `docs/beamtalk-ide-agent.md`, `docs/beamtalk-tooling.md` (§ LiveView IDE), `editors/liveview/README.md`. The only exceptions are what the set-up below names: the stand-in for the agent and Willow's `scripts/`. Don't look at recent issues, pull requests or commits either: they tell you what should happen.
- **Fix nothing.** File it. A larger change is a proposal with a drawing, for the owner to decide.
- **Unclear counts,** also if it works as planned.
- **No signed-in agent.** Use the stand-ins below.
- **Made-up names only** in tasks, commits and pictures (`ann@example.com`). Look at every picture before it leaves the machine: paths, account names, commit authors, keys.
- **Stop only what you started,** by its process id.

## Set up

1. Run `just build`, then `just dist-liveview`, in this repository. Without the first, the second leaves out what the agent needs. Start this in the background first, it is the slowest part. Put this checkout's `target/debug` first in `PATH` and compare `beamtalk --version` with the commit: an installed `beamtalk` would open its own, older IDE.
2. Clone beamtalk-willow twice beside this repository: one copy runs the service, the other is the project that is open in the IDE. Set a made-up git user in the second.
3. **IDE:** in the second copy, `beamtalk ide --no-application`. Don't press "Start it" there: it starts a second Willow. For the agent, put a folder first in `PATH` that has a copy of `editors/liveview/test/support/agent/claude` named `claude`. `BT_IDE_AGENT=claude` turns the agent on. The file's `answer` says which words make it do what: `mcp TOOL {json} then TOOL {json}` changes code through the real workspace, `hang`, `error TEXT` and `todo …` show the other states.
4. **Willow:** a data directory and a factory of your own, with stand-ins for `claude` and `git push`. The scripts in its `scripts/` folder show how. A key for GitHub, even a made-up one, is sent to GitHub: let the last stage end before a push if you don't want that.
   Make at least five tasks: one that waits for an answer, one whose check fails, one that runs long, one with a very long title, and the same text twice. Give the plan a heading, a list, a table and code.
5. **Browser:** the installed Playwright has Chromium only; don't replace it. For WebKit on Ubuntu, `apt-get install webkit2gtk-driver xvfb`, then `xvfb-run WebKitWebDriver --port=4455` and a few HTTP calls (WebDriver). Give the session `webkitgtk:browserOptions` with the binary `/usr/lib/x86_64-linux-gnu/webkit2gtk-4.1/MiniBrowser` and the argument `--automation`.
   Keep one browser process open between steps, so that you can go on where you were.

## The jobs

Take a picture at every step and look at it before the next one. Ask each time: what would I press now, and what do I expect?

**IDE**

1. Find the method that does X, where X is said in everyday words and not by a name from the code.
2. Break a method, see a test fail, find out why from the page alone, mend it.
3. Try something in the box: a value, a mistake, a long result, a question in plain words.
4. Make an actor, send it messages, see what it holds, let it crash, stop it.
5. Let the agent change two methods. Read the question, allow one, look at the changes, undo them, let it do it again.
6. Save, make a branch, commit.

**Willow**

1. Start a task, with a short and with a very long text.
2. Find out why a task waits.
3. Answer a question, once with yes, once with a question of your own.
4. Find out what went wrong with a task that is stuck, and get it going.
5. Read an agent's session.

**For both, on the way**

- Do steps in the wrong order. Press a button with an empty field. Press it twice.
- Leave halfway with something typed. Go back, reload, open the page in a second window.
- Change the same thing from outside, for example the branch in a terminal, and see if the page notices.
- Stop the server while a page is open. Press something. Start it again and wait. Does the page say so, does it come back, is the typed text there?
- A computer's width (1280) and a phone's (390), light and dark, Chromium and WebKit. On a phone, measure how much of the screen the page itself gets.

## Is it a finding?

Look twice before you write it down. In the first walk three "faults" were the walker's own: a selector that hit a text instead of the button, a hidden copy of a control, an input that the stand-in was given wrongly.

- Do it again by hand-like steps, with a visible control (`:visible`), and look at the picture.
- What the stand-in says (the model's name, echoed text) is not the product.
- Note for each: what I wanted, what happened, the picture, and how bad: **wrong or lost**, **in the way**, **ugly**, **wording**.
- Note what is good too, in a line or two, so that nobody mends it away.

## Report

1. **Search the issues for each finding,** in Linear or on GitHub as `.github/issue-tracker.json` says. An open issue that covers it gets a comment with what you saw, not a new issue. If somebody works on that area now, comment there.
2. **File the rest.** Something wrong or lost has an issue of its own. Small things go together in one issue for each product. A larger change has its own issue with a proposal and a drawing. Labels as in `docs/development/issues.md`. Something that could be used to attack somebody goes to the owner only: not into an issue or a comment on GitHub, not into the report, and its picture not onto the branch below.
3. **Pictures** go on a branch `claude/bt-XX-screenshots` (`claude/issue-123-screenshots` for an issue on GitHub) that holds nothing else, linked by commit. The push runs the pre-push checks; start it in the background.
4. **The report is one page:** a comment on the issue with the ten that matter most, worst first, each with its picture and its issue. Then what you didn't walk.
5. Stop what you started.
6. If the walk taught you something about the walk, change this file in a pull request.
