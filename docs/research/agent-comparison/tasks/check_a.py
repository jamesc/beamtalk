"""Task A: the parking fee.  check_a.py PROJECT"""
import os, random, subprocess, sys, tempfile
ENTER = os.environ.get("DEPOT_ENTER", "").split()           # as in lib.py
def fee(a, b):                              # written apart from both solutions
    if b < a: return "error"
    if b - a <= 15: return "0"
    total = 0
    for day in range(a, b, 1440):
        total += min(1800, sum(150 if 420 <= t % 1440 < 1140 else 60 for t in range(day, min(day + 1440, b), 30)))
    return str(total)
edge = [(600,600),(600,615),(600,616),(600,630),(600,631),(419,449),(420,450),(1139,1169),(1140,1170),(1125,1200),(1139,1170),
        (400,460),(0,1440),(0,1441),(600,2040),(600,2041),(600,2060),(1000,1000+3*1440),(1430,1450),(1430,1445),(700,699),(5000,10),(600,960),(600,1200)]
rnd = random.Random(7392)
cases = edge + [(a, a + rnd.choice([20, 90, 400, 1500, 6000]) + rnd.randrange(60)) for a in (rnd.randrange(3000) for _ in range(300))]
f = tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False); f.write("".join(f"{a} {b}\n" for a, b in cases)); f.close()
out = subprocess.run([*ENTER, sys.argv[1] + "/fee", f.name], capture_output=True, text=True, timeout=120).stdout.split("\n")
out = [l for l in out if l.strip()][-len(cases):]
bad = [(c, g, fee(*c)) for c, g in zip(cases, out) if g != fee(*c)] + ["lines"] * (len(out) != len(cases))
print("PASS" if not bad else "FAIL", len(cases) - len(bad), "of", len(cases), bad[:3]); sys.exit(bool(bad))
