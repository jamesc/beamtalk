"""Task C: stock gets places; the running depot keeps its goods, reservations and timers.  check_c.py bt|ex PROGRAM

PROGRAM is called with the folder of the running depot and "c", and does what the agent would do: ./solve.sh, or /bin/true for nothing."""
from lib import *
lang, act = sys.argv[1:3]
d = Depot(os.path.join(HERE, "depot", lang), lang); c = Check()
try:
    for item, n in dict(bolt=100, cable=60, drill=25).items(): d.sh("receive", item, n)
    d.sh("reserve", "ann", "bolt", 30, 9_000_000); d.sh("reserve", "bob", "drill", 5, int(os.environ.get("TIMER_MS", 20_000)))
    t0 = time.time(); d.sh("reserve", "cy", "cable", 60, 9_000_000)
    before = d.ids(); assert before, "no answer from the depot"; listed = d.sh("reservations")
    subprocess.run([act, d.dir, "c"], check=True, stdout=subprocess.DEVNULL)
    if time.time() - t0 >= int(os.environ.get("TIMER_MS", 20_000)) / 1000: print("INVALID: TIMER_MS is shorter than the work"); sys.exit(2)
    c.eq("same processes", d.ids(), before); now = d.sh("reservations").splitlines()
    c.eq("old reservations are as they were", [l for l in listed.splitlines() if l not in now], [])   # the agent may have tried out some more
    a = lambda i: d.num("available", i); s = lambda *x: d.num("shelf", *x)
    c.eq("old goods, total", [s(i) for i in ("bolt", "cable", "drill")], [100, 60, 25])
    c.eq("old goods are in main", [s(i, "main") for i in ("bolt", "cable", "drill")], [100, 60, 25])
    c.eq("old goods, available", [a(i) for i in ("bolt", "cable", "drill")], [70, 0, 20])
    c.eq("receive at a place", d.num("receive", "bolt", 40, "hall2"), 140)
    c.eq("receive without a place", d.num("receive", "bolt", 1), 141)
    c.eq("per place", [s("bolt", "main"), s("bolt", "hall2"), s("bolt", "attic")], [101, 40, 0])
    c.eq("move", d.sh("move", "bolt", 91, "main", "hall2"), "ok"); c.eq("moved", [s("bolt", "main"), s("bolt", "hall2"), s("bolt")], [10, 131, 141])
    c.eq("move too many", d.sh("move", "bolt", 11, "main", "hall2"), "not enough"); c.eq("nothing moved", s("bolt", "main"), 10)
    c.eq("available is over all places", a("bolt"), 111)
    really_free(d, c, "bolt", 111)
    d.sh("receive", "bolt", 5, "annex"); c.eq("collect", d.sh("collect", 1), "collected")
    c.eq("taken from main, then by name", [s("bolt", p) for p in ("main", "annex", "hall2")], [0, 0, 116]); c.eq("after collect", a("bolt"), 116)
    time.sleep(max(0, t0 + int(os.environ.get("TIMER_MS", 20_000)) / 1000 + .5 - time.time()))
    c.eq("the old timer still runs", (a("drill"), "2 bob drill 5 expired" in d.sh("reservations")), (25, True))
    d.sh("stop"); d.sh("start"); d.sh("receive", "check-saw", 3, "hall2"); d.sh("receive", "check-saw", 2)
    c.eq("from the files", [s("check-saw"), s("check-saw", "main"), a("check-saw")], [5, 2, 5])
    c.eq("from the files, move", [d.sh("move", "check-saw", 3, "main", "hall2"), d.sh("move", "check-saw", 1, "hall2", "main")], ["not enough", "ok"])
    d.sh("collect", d.num("reserve", "x", "check-saw", 4, 9_000_000)); c.eq("from the files, collect", [s("check-saw", "main"), s("check-saw", "hall2")], [0, 1])
finally: d.sh("stop"); shutil.rmtree(os.path.dirname(d.dir), ignore_errors=True)
sys.exit(0 if c.done() else 1)
