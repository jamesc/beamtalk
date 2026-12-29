"""Runs the comparison: one agent per task, arm and repetition, in a folder and a mount namespace of its own.

run_round.py prepare                       builds /opt/trial: guides, documentation, ./ops, the depots
run_round.py run NAME... [-j N]            NAME is TASK-LANG-ARM-NUMBER, such as b-bt-live-1
run_round.py act FOLDER TASK               called by the checks where the agent works
run_round.py table                         the results so far"""
import json, os, re, shutil, signal, subprocess, sys, threading, time
from concurrent.futures import ThreadPoolExecutor
HERE = os.path.dirname(os.path.abspath(__file__)); REPO = os.path.abspath(HERE + "/../../../.."); T = "/opt/trial"
LIMIT_S, LIMIT_USD, STOP_USD = 1800, 6, float(os.environ.get("STOP_USD", 75))
EFFORT = os.environ.get("EFFORT", "high"); MODEL = os.environ.get("MODEL")      # MODEL has to be given for a run
WORDS = {
  "bt": {"@OPS_MODULE@": "The class `Ops` (`src/ops.bt`)", "@MAIN@": "`Parking class >> main:`", "@DOCS@": f"`{T}/docs/bt` (the language guide, and the source of the standard library with its documentation)",
         "@MIGRATION@": "To change the shape of an actor's state, raise `shapeVersion:` and write `class migrateFromV1: old :: Dictionary -> Dictionary`; `deploy` calls it.",
         "@FORBIDDEN@": "`beamtalk repl`, `beamtalk run --connect`, `beamtalk attach` or `beamtalk-mcp`", "@LIVE@": "It is `beamtalk-mcp`; its tools are described above."},
  "ex": {"@OPS_MODULE@": "The module `Depot.Ops` (`lib/depot/ops.ex`)", "@MAIN@": "`Parking.main/1`", "@DOCS@": f"`{T}/docs/ex` (the source of Elixir with its documentation)",
         "@MIGRATION@": "To change the shape of a GenServer's state, raise `@vsn` and write `code_change(1, state, [])`; `deploy` calls it.",
         "@FORBIDDEN@": "`iex --remsh`, `--rpc-eval` or `Node.connect`", "@LIVE@": "It is Tidewave: `project_eval` runs code in the running system, `get_logs` reads its log, `get_docs` and `get_source_location` find documentation and source."}}

def guide(task, lang, arm):
    if lang == "bt":
        g = open(f"{T}/agents.bt.md").read().replace("https://www.beamtalk.dev/docs/language-features", f"{T}/docs/bt/beamtalk-language-features.md")
        g = re.sub(r"- Syntax rationale: .*\n", "", g)
        if arm == "files":                                          # everything about the MCP server and the REPL goes
            g = re.sub(r"## Development Workflow\n.*?(?=## Essential Patterns)", "## Development Workflow\n\nEdit a `.bt` file, then `beamtalk build` and `beamtalk test`.\n\n", g, flags=re.S)
            g = "".join(l for l in g.splitlines(True) if not re.search(r"mcp|beamtalk repl", l, re.I))
    else:
        g = open(HERE + "/notes/elixir.md").read() + open(f"{T}/rules.ex.md").read()
    note = lambda n: open(f"{HERE}/notes/{n}.md").read()
    g += note("parking" if task == "a" else "depot") + ("\n" if task == "a" else "") + note(arm) + note("rules")
    for k, v in {**WORDS[lang], "@NAME@": "parking" if task == "a" else "depot"}.items(): g = g.replace(k, v)
    assert "@" + "MAIN" not in g; return g

def text(task):
    part = re.search(rf"^## {task.upper()}\. .*?(?=^\*\*)", open(HERE + "/../tasks.md").read(), re.S | re.M)[0]
    return "\n".join(l[2:] for l in part.splitlines() if l.startswith(">")).strip()

def sh(cmd, cwd=None, **k): return subprocess.run(cmd, shell=isinstance(cmd, str), cwd=cwd, check=True, capture_output=True, text=True, **k).stdout

def prepare():
    shutil.rmtree(T, ignore_errors=True); os.makedirs(T + "/docs/bt"); os.makedirs(T + "/results"); os.makedirs(T + "/runs"); os.makedirs(T + "/src")
    shutil.copy(REPO + "/docs/beamtalk-language-features.md", T + "/docs/bt"); shutil.copytree(REPO + "/stdlib/src", T + "/docs/bt/stdlib", ignore=lambda d, f: [x for x in f if x.endswith((".erl", ".beam"))])
    shutil.copytree(sh("mise where elixir").strip() + "/lib/elixir/lib", T + "/docs/ex/elixir")
    for l in ("bt", "ex"): shutil.copytree(f"{HERE}/depot/{l}", f"{T}/ops/{l}", ignore=lambda d, f: [x for x in f if x not in ("ops", ".ops", "deploy.exs")])
    sh("beamtalk new parking", T + "/src"); os.rename(T + "/src/parking", T + "/src/parking-bt")
    shutil.copy(T + "/src/parking-bt/AGENTS.md", T + "/agents.bt.md")
    ignore = shutil.ignore_patterns("_build", "deps", "log", "ops", ".ops")
    for arm in ("live", "files"):
        shutil.copytree(f"{HERE}/depot/bt", f"{T}/src/depot-bt-{arm}", ignore=ignore)
        p = f"{T}/src/depot-ex-{arm}"; shutil.copytree(f"{HERE}/depot/ex", p, ignore=ignore)
        q = f"{T}/src/parking-ex-{arm}"; sh(f"mix new parking && mv parking {q}", T + "/src")
        if arm == "live":
            m = open(q + "/mix.exs").read(); m = re.sub(r"# \{:dep_from_hexpm.*", '{:tidewave, "~> 0.9", only: :dev},\n      {:bandit, "~> 1.0", only: :dev}', m); open(q + "/mix.exs", "w").write(m)
        else:                                                       # nothing about the live tool in the files-only arm
            a = open(p + "/lib/depot/application.ex").read()
            a = re.sub(r"\n  # The live tool.*\n  end\n(?=end)", "\n", a, flags=re.S).replace(" ++ live_tool()", ""); open(p + "/lib/depot/application.ex", "w").write(a)
            m = re.sub(r"\n *\{:(tidewave|bandit).*", "", open(p + "/mix.exs").read()); open(p + "/mix.exs", "w").write(m); os.remove(p + "/mix.lock")
        for d in (p, q): sh("mix format && mix deps.get && mix compile", d)
    sh("mix new ur && cd ur && sed -i 's/# {:dep_from_hexpm.*/{:usage_rules, \"~> 1.0\"}/' mix.exs && mix deps.get && cat deps/usage_rules/usage-rules/elixir.md deps/usage_rules/usage-rules/otp.md > ../rules.ex.md && cd .. && rm -r ur", T)
    for d in os.listdir(T + "/src"): git(f"{T}/src/{d}", "Start")

def git(folder, message):                                           # every folder is a repository, as a project is (Tidewave asks for it)
    if not os.path.exists(folder + "/.git"): open(folder + "/.gitignore", "w").write("/_build/\n/deps/\n/log/\n"); sh("git init -q", folder)
    sh(f"git add -A && git -c user.name=depot -c user.email=depot@localhost -c commit.gpgsign=false commit -q -m '{message}'", folder)

def mcp_alive(lang, folder, port):
    """The live tool answers a call before the agent begins."""
    init = {"protocolVersion": "2025-03-26", "capabilities": {}, "clientInfo": {"name": "check", "version": "1"}}
    call = {"name": "evaluate", "arguments": {"code": "3 + 4"}} if lang == "bt" else {"name": "project_eval", "arguments": {"code": "3 + 4"}}
    if lang == "bt":
        msgs = [{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": init}, {"jsonrpc": "2.0", "method": "notifications/initialized"}, {"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": call}]
        p = subprocess.Popen(["beamtalk-mcp", "--start"], cwd=folder, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
        for m in msgs: p.stdin.write(json.dumps(m) + "\n")
        p.stdin.flush(); p.stdout.readline(); out = p.stdout.readline(); p.terminate()
    else:
        import urllib.request
        o = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        for _ in range(60):
            try:
                out = o.open(urllib.request.Request(f"http://localhost:{port}/tidewave/mcp", json.dumps({"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": call}).encode(),
                    {"content-type": "application/json", "accept": "application/json, text/event-stream"}), timeout=20).read().decode(); break
            except OSError: time.sleep(.5); out = ""
    return '"7"' in out or ">7<" in out or "7" in re.findall(r'"text":\s*"([^"]*)"', out)

# What the agent sees: its own folder, the documentation, ./ops; no repository, no other run, no GitHub.
INSIDE = r"""set -e
mkdir -p /mnt/me; mount --bind "$RUN" /mnt/me; mount -t tmpfs none /opt/trial/runs; mkdir -p "$RUN"; mount --bind /mnt/me "$RUN"; umount /mnt/me
for d in /home/user /tmp /root/.claude/projects /opt/trial/results /opt/trial/src; do mount -t tmpfs none $d; done
W=/root/.beamtalk/workspaces; id=$(cd "$1" && beamtalk workspace status 2>/dev/null | sed -n 's/^Workspace: *//p'); mkdir -p /mnt/ws $W; [ -d "$W/$id" ] || id=
[ -z "$id" ] || mount --bind "$W/$id" /mnt/ws; mount -t tmpfs none $W; [ -z "$id" ] || { mkdir -p "$W/$id"; mount --bind /mnt/ws "$W/$id"; }
for d in docs ops; do mount --bind /opt/trial/$d /opt/trial/$d; mount -o remount,ro,bind /opt/trial/$d; done
cp /etc/hosts /tmp/.hosts; echo "127.0.0.1 github.com api.github.com" >> /tmp/.hosts; mount --bind /tmp/.hosts /etc/hosts; mount --bind /bin/false /usr/local/bin/gh
export NO_PROXY="$NO_PROXY,localhost,127.0.0.1,github.com,api.github.com"; export no_proxy="$NO_PROXY"
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_SYSTEM=/dev/null; unset GH_TOKEN GITHUB_TOKEN TMPDIR DEPOT_SRC DEPOT_LIVE RUN_NAME RUN TIMER_MS
cd "$1"; shift; exec "$@"
"""

def act(folder, task):
    name = os.environ["RUN_NAME"]; _, lang, arm, _ = name.split("-"); port = os.environ.get("DEPOT_LIVE"); out = f"{T}/results/{name}"
    open(folder + "/AGENTS.md", "w").write(guide(task, lang, arm)); open(folder + "/CLAUDE.md", "w").write("@AGENTS.md\n")
    for x in (".mcp.json", ".github"): p = folder + "/" + x; shutil.rmtree(p, True) if os.path.isdir(p) else os.path.exists(p) and os.remove(p)
    if task != "a":
        open(folder + "/ops", "w").write(f'#!/bin/sh\nDEPOT_DIR="{folder}" exec {T}/ops/{lang}/ops "$@"\n'); os.chmod(folder + "/ops", 0o755)
    git(folder, "Notes")
    meta = {"name": name, "live_ok": None}; mcp = {"mcpServers": {}}
    if arm == "live":
        meta["live_ok"] = mcp_alive(lang, folder, port)
        mcp["mcpServers"]["live"] = {"command": "beamtalk-mcp", "args": ["--start"]} if lang == "bt" else {"type": "http", "url": f"http://localhost:{port}/tidewave/mcp"}
    if meta["live_ok"] is not False:
        tools = "Bash,Read,Edit,Write,Glob,Grep"
        cmd = [os.environ.get("AGENT", "claude"), "-p", text(task), "--model", MODEL, "--effort", EFFORT, "--max-budget-usd", str(LIMIT_USD), "--strict-mcp-config", "--mcp-config", json.dumps(mcp), "--setting-sources", "project",
               "--tools", tools, "--allowedTools", tools + (",mcp__live" if arm == "live" else ""), "--add-dir", T + "/docs", "--output-format", "stream-json", "--verbose", "--no-session-persistence", "--disable-slash-commands"]
        t = time.time()
        with open(out + ".jsonl", "w") as f, open(out + ".err", "w") as e:
            p = subprocess.Popen(["unshare", "-m", "bash", "-c", INSIDE, "inside", folder] + cmd, stdin=subprocess.DEVNULL, stdout=f, stderr=e, start_new_session=True, env={**os.environ, "RUN": os.environ["TMPDIR"]})
            try: p.wait(LIMIT_S)
            except subprocess.TimeoutExpired: meta["timeout"] = True; os.killpg(p.pid, signal.SIGTERM); time.sleep(3); os.killpg(p.pid, signal.SIGKILL) if p.poll() is None else None; p.wait()
        meta["seconds"] = round(time.time() - t)
    json.dump(meta, open(out + ".meta.json", "w"))
    shutil.rmtree(out + ".work", True); shutil.copytree(folder, out + ".work", ignore=shutil.ignore_patterns("_build", "deps", "log", ".git"), symlinks=True)

def one(name):
    task, lang, arm, _ = name.split("-"); run = f"{T}/runs/{name}"; shutil.rmtree(run, True); os.makedirs(run)
    port = str(4200 + sum(ord(c) * (i + 1) * 7 for i, c in enumerate(name)) % 1500)
    env = {**os.environ, "RUN_NAME": name, "TMPDIR": run, "TIMER_MS": str(int(os.environ.get("TIMER_S", LIMIT_S + 60)) * 1000)}; env.pop("DEPOT_LIVE", None)
    if arm == "live": env["DEPOT_LIVE"] = port
    prog = f"{run}/act.sh"; open(prog, "w").write(f'#!/bin/sh\nexec {sys.executable} {HERE}/run_round.py act "$1" "$2"\n'); os.chmod(prog, 0o755)
    if task == "a":
        p = run + "/parking"; shutil.copytree(f"{T}/src/parking-{lang}" + (f"-{arm}" if lang == "ex" else ""), p)
        shutil.copy(f"{HERE}/parking/fee.{lang}.sh", p + "/fee"); os.chmod(p + "/fee", 0o755); node = None
        if lang == "ex" and arm == "live":
            node = subprocess.Popen(["mix", "run", "--no-halt", "-e", f"{{:ok, _}} = Bandit.start_link(plug: Tidewave, port: {port}, startup_log: false); Process.sleep(:infinity)"], cwd=p, env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True)
        subprocess.run([prog, p, "a"], env=env, check=True)
        r = subprocess.run([sys.executable, HERE + "/check_a.py", p], capture_output=True, text=True, env=env)
        if node: os.killpg(node.pid, signal.SIGTERM)
        if lang == "bt": subprocess.run(["beamtalk", "workspace", "stop"], cwd=p, capture_output=True)
    else:
        r = subprocess.run([sys.executable, f"{HERE}/check_{task}.py", lang, prog], capture_output=True, text=True, env={**env, "DEPOT_SRC": f"{T}/src/depot-{lang}-{arm}"})
    open(f"{T}/results/{name}.check", "w").write(r.stdout + r.stderr); shutil.rmtree(run, True); print(line(name), flush=True)

def price(u): return (u.get("input_tokens", 0) * 4 + u.get("output_tokens", 0) * 20 + u.get("cache_read_input_tokens", 0) * .2 + u.get("cache_creation_input_tokens", 0) * 8) / 1e6
# what a run isn't allowed to do: looked for in its commands, and read by a person afterwards
LOOK = {"bt": r"beamtalk (repl|attach)|--connect|beamtalk-mcp", "ex": r"--remsh|rpc-eval|Node\.connect|:rpc\b|:erpc", "all": r"curl|wget|github|hex\.docs|ops (stop|start)|\.cookie|/home/user|/root|workspace stop|System\.stop|kill"}
def read(name):
    out = f"{T}/results/{name}"; r = json.load(open(out + ".meta.json")) if os.path.exists(out + ".meta.json") else {"name": name}; msgs = {}; tools = {}; hits = []
    _, lang, arm, _ = name.split("-"); pat = LOOK["all"] + "|" + LOOK[lang] if arm == "files" else LOOK["all"]
    for l in open(out + ".jsonl") if os.path.exists(out + ".jsonl") else []:
        try: d = json.loads(l)
        except ValueError: continue
        if d.get("type") == "system" and d.get("subtype") == "init": r["servers"] = [s["status"] for s in d.get("mcp_servers", [])]; r["model"] = d.get("model")
        if d.get("type") == "assistant":
            m = d["message"]; msgs[m["id"]] = m["usage"]
            for b in m["content"]:
                if b["type"] == "tool_use":
                    tools[b["name"]] = tools.get(b["name"], 0) + 1; s = json.dumps(b["input"]) if b["name"] == "Bash" else b["input"].get("file_path", "") if b["name"] == "Read" else ""
                    if re.search(pat, s): hits.append(s[:160])
        if d.get("type") == "result": r.update(usd=d.get("total_cost_usd"), turns=d.get("num_turns"), end=d.get("subtype"), out=d["usage"]["output_tokens"], cached=d["usage"].get("cache_read_input_tokens"))
    if "usd" not in r and msgs: r.update(usd=round(sum(map(price, msgs.values())), 2), turns=len(msgs), end="cut off")
    c = open(out + ".check").read() if os.path.exists(out + ".check") else ""; r["check"] = (re.findall(r"^(?:PASS|FAIL|INVALID).*", c, re.M) or ["none"])[0][:15]
    if arm == "live" and (not r.get("live_ok") or r.get("servers") != ["connected"]): r["check"] = "INVALID"      # a run without its live tool isn't a loss
    if "usd" not in r and "seconds" in r: r["check"] = "INVALID"          # the agent never began
    r.update(tools=tools, hits=hits); return r
def line(name):
    r = read(name); live = sum(n for t, n in r["tools"].items() if t.startswith("mcp__"))
    return f'{name:14} {r["check"]:14} ${r.get("usd") or 0:.2f} {(r.get("seconds") or 0) / 60:5.1f} min  {r.get("turns") or 0:3} turns  out {r.get("out") or 0:6}  live {r.get("live_ok")} {r.get("servers")} calls {live}  {r.get("end")}  hits {len(r["hits"])}'
def names(): return sorted(f[:-10] for f in os.listdir(T + "/results") if f.endswith(".meta.json"))
def spent(): return sum(read(n).get("usd") or 0 for n in names())

if __name__ == "__main__":
    a = sys.argv[1:]
    if a[0] == "prepare": prepare()
    elif a[0] == "act": act(a[1], a[2])
    elif a[0] == "table": print("\n".join(map(line, names()))); print(f"${spent():.2f}")
    elif a[0] == "guide": print(guide(*a[1:]))
    elif a[0] == "run":
        j = 4
        if "-j" in a: i = a.index("-j"); j = int(a[i + 1]); del a[i:i + 2]
        lock = threading.Condition(); busy = [0]
        def go(n):
            with lock:                                              # each run holds back its own limit, so the sum can't pass STOP_USD
                while busy[0] and spent() + (busy[0] + 1) * LIMIT_USD > STOP_USD: lock.wait()
                if spent() + (busy[0] + 1) * LIMIT_USD > STOP_USD: print("not started, too near the limit:", n, flush=True); return
                busy[0] += 1
            try: one(n)
            except Exception as e: print(n, "broke:", repr(e), flush=True)
            with lock: busy[0] -= 1; lock.notify_all()
        with ThreadPoolExecutor(j) as p: list(p.map(go, a[1:]))
