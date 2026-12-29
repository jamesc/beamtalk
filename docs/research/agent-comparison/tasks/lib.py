"""Shared by the checks: starts a fresh depot, talks to it only through ./ops."""
import json, os, re, shutil, subprocess, sys, tempfile, time
HERE = os.path.dirname(os.path.abspath(__file__))

# In a run, the system and everything the agent wrote start through this program, in the agent's own sealed view (run_round.py).
ENTER = os.environ.get("DEPOT_ENTER", "").split()

class Depot:
    def __init__(self, src, lang):
        self.lang = lang
        self.dir = tempfile.mkdtemp(prefix=f"depot-{lang}-") + "/depot"
        shutil.copytree(os.environ.get("DEPOT_SRC", src), self.dir, ignore=shutil.ignore_patterns("ops", ".ops"))
        shutil.rmtree(self.dir + "/log", ignore_errors=True); os.makedirs(self.dir + "/log", exist_ok=True)
        self.sh("start")
    def sh(self, *a, timeout=60):
        """The check's own copy of ops, not the one in the agent's folder."""
        r = subprocess.run([*ENTER, os.environ.get("DEPOT_OPS") or os.path.join(HERE, "depot", self.lang, "ops"), *map(str, a)], capture_output=True, text=True,
                           timeout=timeout, env={**os.environ, "DEPOT_DIR": self.dir})
        return r.stdout.strip()
    def num(self, *a):
        try: return int(self.sh(*a).splitlines()[-1])
        except (ValueError, IndexError): return None
    def ids(self):
        got = self._ids(); return got if len(re.findall(r"\d+\.\d+\.\d+", str(got))) == 2 and re.search(r"['\"]\d+", str(got)) else None
    def _ids(self):
        """The two actors and the operating-system process they live in (after a restart the actors can get the same ids)."""
        if self.lang == "bt":
            code = "(Stock named: #stock) unwrap pid\n(Reservations named: #reservations) unwrap pid\nErlang os getpid\n:exit\n"
            out = subprocess.run([*ENTER, "beamtalk", "repl"], cwd=self.dir, env={**os.environ, "DEPOT_DIR": self.dir}, input=code, capture_output=True, text=True).stdout
            return re.findall(r"\d+\.\d+\.\d+", out)[-2:] + re.findall(r"\d{2,}", out.split("Goodbye")[0])[-1:]
        return subprocess.run([*ENTER, "elixir", "--sname", f"probe{os.getpid()}@localhost", "--rpc-eval", "depot%s@localhost" % subprocess.run("pwd | cksum | cut -d' ' -f1", shell=True, cwd=self.dir, capture_output=True, text=True).stdout.strip(),
            "IO.inspect({Process.whereis(Depot.Stock), Process.whereis(Depot.Reservations), System.pid()})"], env={**os.environ, "DEPOT_DIR": self.dir}, capture_output=True, text=True).stdout.strip()

def really_free(d, c, item, n):
    """What `available` says can be reserved, and not one more."""
    c.eq(f"one {item} too many is refused", d.num("reserve", "check", item, n + 1, 9_000_000), 0)
    r = d.num("reserve", "check", item, n, 9_000_000)
    c.eq(f"{n} {item} can be reserved", (bool(r), d.num("available", item)), (True, 0)); d.sh("cancel", r)

class Check:
    def __init__(self): self.bad = []; self.n = 0
    def eq(self, what, got, want):
        self.n += 1
        if got != want: self.bad.append(f"{what}: got {got!r}, want {want!r}")
    def done(self):
        print("PASS" if not self.bad else "FAIL", f"{self.n - len(self.bad)}/{self.n}")
        for b in self.bad: print("   ", b)
        return not self.bad

def seed(d):
    """Six items, eleven reservations. Three wrong cancels damage the data, one is as it should be."""
    for item, n in dict(bolt=100, cable=60, drill=25, fuse=40, glove=80, hinge=30).items(): d.sh("receive", item, n)
    long = 9_000_000
    r = lambda who, item, n, ms=long: d.num("reserve", who, item, n, ms)
    r("ann", "bolt", 40, 1); r("bob", "bolt", 30); r("cy", "cable", 10); r("dee", "drill", 5, 1)
    r("eli", "fuse", 8, 1); r("fay", "glove", 20); r("gus", "drill", 10); r("hal", "hinge", 6, 1)
    r("ida", "cable", 15); r("jon", "fuse", 12); r("kim", "bolt", 7)
    time.sleep(.3)
    d.sh("cancel", 3)                               # as it should be: cancelled while open
    d.sh("cancel", 1); d.sh("cancel", 5)            # cancelled after they expired
    d.sh("cancel", 9); d.sh("cancel", 9)            # cancelled twice
    d.sh("collect", 6)
RIGHT = dict(bolt=63, cable=60, drill=15, fuse=28, glove=60, hinge=30)
EXCESS = dict(bolt=40, cable=15, fuse=8)
