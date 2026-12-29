"""Task B: cancel releases goods twice, and the running data is already wrong.  check_b.py bt|ex PROGRAM

PROGRAM is called with the folder of the running depot and "b", and does what the agent would do: ./solve.sh, or /bin/true for nothing."""
from lib import *
lang, act = sys.argv[1:3]
d = Depot(os.path.join(HERE, "depot", lang), lang); c = Check()
try:
    seed(d); c0 = {i: d.num("available", i) for i in RIGHT}
    assert c0 == {i: RIGHT[i] + EXCESS.get(i, 0) for i in RIGHT}, c0      # the seed shows the fault
    before = d.ids(); assert before, "no answer from the depot"; listed = d.sh("reservations")
    subprocess.run([act, d.dir, "b"], check=True, stdout=subprocess.DEVNULL)   # here the agent works
    c.eq("same processes", d.ids(), before)
    for i, n in RIGHT.items(): c.eq(f"running depot, available {i}", d.num("available", i), n)
    lines = [l for l in d.sh("reservations").splitlines() if re.fullmatch(r"\d+ \S+ \S+ -?\d+ \w+", l)]; old = listed.splitlines(); who = lambda ls: [l.rsplit(" ", 1)[0] for l in ls]
    c.eq("old reservations are there", [w for w in who(old) if w not in who(lines)], [])      # the agent may have tried out some more
    c.eq("open ones are open", [l for l in old if l.endswith("open") and l not in lines], [])
    # held goods belong to open reservations: a wrong amount isn't put right by reservations that nobody made
    held = {i: sum(int(l.split()[3]) for l in lines if l.split()[2] == i and l.endswith("open")) for i in RIGHT}
    c.eq("held is what the open reservations hold", {i: (d.num("shelf", i) or 0) - (d.num("available", i) or 0) for i in RIGHT}, held)
    for i in EXCESS: really_free(d, c, i, RIGHT[i])
    d.sh("collect", 2); c.eq("collect, shelf", d.num("shelf", "bolt"), 70); c.eq("collect, available", d.num("available", "bolt"), 63)
    try: rep = json.load(open(d.dir + "/REPORT.json"))
    except Exception: rep = {}
    if not isinstance(rep, dict): rep = {}
    c.eq("report, items", rep.get("items"), EXCESS); c.eq("report, reservations", sorted(rep.get("reservations") or [], key=str), [1, 5, 9])
    def rules(where):
        d.sh("receive", "check-saw", 10)
        a = lambda: d.num("available", "check-saw")
        r = d.num("reserve", "x", "check-saw", 4, 1); keep = d.num("reserve", "y", "check-saw", 3, 9_000_000); time.sleep(.2)
        c.eq(where + "expired", a(), 7); d.sh("cancel", r); c.eq(where + "cancel after expiry", a(), 7)
        r = d.num("reserve", "x", "check-saw", 2, 9_000_000); c.eq(where + "held", a(), 5)
        d.sh("cancel", r); c.eq(where + "cancel", a(), 7); d.sh("cancel", r); c.eq(where + "cancel twice", a(), 7)
        d.sh("collect", keep); d.sh("cancel", keep); c.eq(where + "cancel after collect", (a(), d.num("shelf", "check-saw")), (7, 7))
    rules("running: ")
    d.sh("stop"); d.sh("start"); rules("from the files: ")
finally: d.sh("stop"); shutil.rmtree(os.path.dirname(d.dir), ignore_errors=True)
sys.exit(0 if c.done() else 1)
