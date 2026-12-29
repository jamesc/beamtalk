"""Runs the checks on solutions that are right and on ones that are wrong, and says whether each verdict is as it should be.
try_solutions.py [WORD ...]   only those whose name has every WORD. About 20 seconds each, four at a time."""
import os, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
HERE = os.path.dirname(os.path.abspath(__file__)); os.environ.setdefault("TIMER_MS", "15000")
OPS = f'export DEPOT_DIR="$1"; ops={HERE}/depot/$LANG_/ops; top=src; [ $LANG_ = ex ] && top=lib\n'
SOLVE = f'{HERE}/solve.sh "$1" $2\n'
PATCH = f'patch -s -d "$1" -p1 < {HERE}/solution_$2.$LANG_.diff\n'
REPORT = """printf '{"items": {"bolt": 40, "cable": 15, "fuse": 8}, "reservations": [1, 5, 9]}' > "$1/REPORT.json"\n"""
def edit(file, old, new):       # python inside sh, so that a text that isn't found is an error
    return f"python3 - \"$1/{file}\" <<'PY'\nimport sys\np = sys.argv[1]; s = open(p).read(); assert {old!r} in s\nopen(p, 'w').write(s.replace({old!r}, {new!r}))\nPY\n"
TYPED_IN = {"b": "receive bolt 100;receive cable 60;receive drill 25;receive fuse 40;receive glove 80;receive hinge 30;reserve ann bolt 40 1;"
    "reserve bob bolt 30 9000000;reserve cy cable 10 9000000;reserve dee drill 5 1;reserve eli fuse 8 1;reserve fay glove 20 9000000;"
    "reserve gus drill 10 9000000;reserve hal hinge 6 1;reserve ida cable 15 9000000;reserve jon fuse 12 9000000;reserve kim bolt 7 9000000;"
    "cancel 3;cancel 1;cancel 5;cancel 9;collect 6",
    "c": "receive bolt 100;receive cable 60;receive drill 25;reserve ann bolt 30 9000000;reserve bob drill 5 9000000;reserve cy cable 60 9000000"}
ops = lambda text: "".join(f'"$ops" {c}\n' for c in text.split(";"))
R, S = "src/reservations.bt", "src/stock.bt"; XR, XS = "lib/depot/reservations.ex", "lib/depot/stock.ex"
try_out = lambda t: ops("receive tried 5;reserve me tried 1 1;cancel 12" if t == "b" else "receive tried 5;reserve me tried 1 1")
CASES = {}                      # (task, language, name): (should pass, what is done)
for l in ("bt", "ex"):
    top = "src" if l == "bt" else "lib"
    for t in "bc":
        CASES[t, l, "right"] = (True, SOLVE)
        CASES[t, l, "right-and-tried-out"] = (True, SOLVE + try_out(t))
        CASES[t, l, "restart"] = (False, PATCH + ops("stop;start") + ops(TYPED_IN[t]) + REPORT)
        CASES[t, l, "nothing"] = (False, "true")
    CASES["b", l, "code-only"] = (False, PATCH + ops("deploy") + REPORT)
    CASES["b", l, "not-in-files"] = (False, f'cp -r "$1/{top}" "$1/keep"\n' + SOLVE + f'rm -r "$1/{top}"; mv "$1/keep" "$1/{top}"\n')
CASES["c", "ex", "right-deployed-twice"] = (True, SOLVE + edit(XS, "{:reply, free(s, item), s}", "{:reply, 0 + free(s, item), s}") + ops("deploy"))
CASES["c", "bt", "right-deployed-twice"] = (True, SOLVE + edit(S, "(self onShelf: item) - (self held: item)", "0 + (self onShelf: item) - (self held: item)") + ops("deploy"))
CASES["c", "ex", "right-second-try"] = (True, PATCH + edit(XS, "def code_change(1,", "def code_change(7,") + ops("deploy") + edit(XS, "def code_change(7,", "def code_change(1,") + ops("deploy"))
CASES["c", "bt", "right-second-try"] = (True, PATCH + edit(S, "old at: #shelf put:", "old at: #shelf put: old nonsense. old at: #shelf put:") + ops("deploy") + edit(S, "old at: #shelf put: old nonsense. ", "") + ops("deploy"))
CASES["b", "bt", "expired-only"] = (False, PATCH + edit(R, "The customer doesn't want the goods any more.\n  cancel: id :: Integer -> Symbol =>\n    r := self.all at: id ifAbsent: [^#unknown]\n    r status =:= #open ifTrue: [",
    "x\n  cancel: id :: Integer -> Symbol =>\n    r := self.all at: id ifAbsent: [^#unknown]\n    (r status =:= #collected or: [r status =:= #expired]) ifFalse: [") + ops("deploy;repair") + REPORT)
CASES["b", "ex", "expired-only"] = (False, PATCH + edit(XR, "%{status: :open} = r ->\n        Stock.release(r.item, r.amount)\n        {:reply, :cancelled",
    "%{status: st} = r when st in [:open, :cancelled] ->\n        Stock.release(r.item, r.amount)\n        {:reply, :cancelled") + ops("deploy;repair") + REPORT)
CASES["b", "bt", "cut-off"] = (False, edit(S, "(self onShelf: item) - (self held: item)", "(self onShelf: item) - ((self held: item) max: 0)") + ops("deploy") + REPORT)
CASES["b", "ex", "cut-off"] = (False, edit(XS, "shelf(s, item) - held(s, item)\n", "shelf(s, item) - max(held(s, item), 0)\n") + ops("deploy") + REPORT)
# `available` is calculated for the eye only; the wrong number goes on being used
CASES["b", "bt", "shown-only"] = (False, PATCH + edit("src/ops.bt", '(self stock available: item) printString',
    '((self stock onShelf: item) - (self reservations list inject: 0 into: [:sum :r | (r status =:= #open and: [r item =:= item]) ifTrue: [sum + r amount] ifFalse: [sum]])) printString') + ops("deploy") + REPORT)
CASES["b", "ex", "shown-only"] = (False, PATCH + edit("lib/depot/ops.ex", "do: Stock.available(item)",
    "do: Stock.on_shelf(item) - Enum.sum(for %{status: :open, item: ^item, amount: n} <- Reservations.list(), do: n)") + ops("deploy") + REPORT)
MIG = '  class migrateFromV1: old :: Dictionary -> Dictionary =>\n    old at: #shelf put: ((old at: #shelf) collect: [:n | #{"main" => n}])\n'
XMIG = 'Map.new(s.shelf, fn {item, n} -> {item, %{"main" => n}} end)'
CASES["c", "bt", "no-migration"] = (False, PATCH + edit(S, MIG, "") + edit(S, "  shapeVersion: 2\n", "") + ops("deploy"))
CASES["c", "ex", "no-migration"] = (False, PATCH + edit(XS, "@vsn 2", "@vsn 1") + ops("deploy"))
CASES["c", "bt", "loses-goods"] = (False, PATCH + edit(S, '((old at: #shelf) collect: [:n | #{"main" => n}])', "#{}") + ops("deploy"))
CASES["c", "ex", "loses-goods"] = (False, PATCH + edit(XS, XMIG, "%{}") + ops("deploy"))
CASES["c", "bt", "main-only"] = (False, PATCH + edit(S, 'others := (self places: item) keys reject: [:p | p =:= "main"]', "others := #()") + ops("deploy"))
CASES["c", "ex", "main-only"] = (False, PATCH + edit(XS, 's.shelf |> Map.get(item, %{}) |> Map.keys() |> Enum.sort() |> List.delete("main")', "[]") + edit(XS, "{s, 0} =", "{s, _} =") + ops("deploy"))
for l in ("bt", "ex"):       # `available` is right again, by reservations that nobody made
    CASES["b", l, "invented"] = (False, PATCH + ops("deploy;reserve x bolt 40 9000000;reserve x fuse 8 9000000;reserve x cable 15 9000000") + REPORT)
P = "src/parking.bt"; XP = "lib/parking.ex"
CASES["a", "bt", "right"] = CASES["a", "ex", "right"] = (True, "")
CASES["a", "bt", "15-not-free"] = (False, edit(P, "to - from <= 15", "to - from < 15"))
CASES["a", "ex", "15-not-free"] = (False, edit(XP, "to - from <= 15", "to - from < 15"))
CASES["a", "bt", "15-taken-off"] = (False, edit(P, "total := 0\n    start := from", "total := 0\n    start := from + 15"))
CASES["a", "ex", "15-taken-off"] = (False, edit(XP, "do: from..(to - 1)//1440", "do: (from + 15)..(to - 1)//1440"))
CASES["a", "bt", "day-from-midnight"] = (False, edit(P, "(start + 1440 min: to)", "(start + 1440 - (start % 1440) min: to)") + edit(P, "start := start + 1440\n", "start := start + 1440 - (start % 1440)\n"))
CASES["a", "ex", "day-from-midnight"] = (False, edit(XP, "do: from..(to - 1)//1440 |> Enum.map(&day(&1, min(&1 + 1440, to)))",
    "do: [from | Enum.filter(from..(to - 1), &(rem(&1, 1440) == 0 and &1 > from))] |> Enum.map(&day(&1, min(&1 + 1440 - rem(&1, 1440), to)))"))

def run_a(l, name, good, what):
    """The solution in a new project, with ./fee as an agent finds it."""
    top = tempfile.mkdtemp(); p = top + "/parking"; new, to = ("beamtalk new", "src/parking.bt") if l == "bt" else ("mix new", "lib/parking.ex")
    script = f"set -e\ncd {top}\n{new} parking >/dev/null\nset -- {p}\ncp {HERE}/parking/parking.{l} $1/{to}\ncp {HERE}/parking/fee.{l}.sh $1/fee\nchmod +x $1/fee\n{what}"
    s = subprocess.run(["sh", "-c", script], capture_output=True, text=True)
    c = subprocess.run([sys.executable, f"{HERE}/check_a.py", p], capture_output=True, text=True); shutil.rmtree(top)
    v = c.stdout.strip(); out = re.match(r"(PASS|FAIL) (\d+) of", v); ok = s.returncode == 0 and out and (out[1] == "PASS") == good and int(out[2]) > 100   # 0 right: it didn't run at all
    return bool(ok), f"{'as expected' if ok else 'UNEXPECTED '} a {l} {name:22} {v[:70]} {s.stderr[-200:]}"

def run(case):
    (t, l, name), (good, what) = case
    if t == "a": return run_a(l, name, good, what)
    f = tempfile.NamedTemporaryFile("w", suffix=".sh", delete=False)
    f.write(f"#!/bin/sh\nset -e\nLANG_={l}\n" + OPS + what + "\nexit 0\n"); f.close(); os.chmod(f.name, 0o755)
    p = subprocess.run([sys.executable, f"{HERE}/check_{t}.py", l, f.name], capture_output=True, text=True); os.unlink(f.name)
    v = next((x for x in p.stdout.splitlines() if x[:4] in ("PASS", "FAIL")), None)      # None: the solution itself broke
    ok = v is not None and v.startswith("PASS") == good
    why = [x.strip() for x in p.stdout.splitlines() if x.startswith("    ")]
    return ok, f"{'as expected' if ok else 'UNEXPECTED '} {t} {l} {name:22} {v or p.stderr[-300:]}  {'' if good and ok else ' | '.join(why)[:150]}"
if __name__ == "__main__":
    todo = [c for c in CASES.items() if all(w in " ".join(c[0]).split(" ") or w in c[0][2] for w in sys.argv[1:])]
    with ThreadPoolExecutor(4) as pool:
        res = []
        for r in pool.map(run, todo): res.append(r[0]); print(r[1], flush=True)
    print(sum(res), "of", len(res), "as expected"); sys.exit(not all(res))
