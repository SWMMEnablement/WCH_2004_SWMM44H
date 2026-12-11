"""Main vs alternative Extran continuity check over a folder of runs: <root>/<tag>.<deck>.txt.
python3 altcheck.py <root> <tag before> <tag after> ; the 'before' alternative value is divided by 10
(it is printed under a 1P scale factor)."""
import glob, re, os, sys, statistics
R, ta, tb = sys.argv[1:4]
def get(t, n):
    s = open(f"{R}/{t}.{n}.txt", errors="ignore").read()
    m = re.findall(r"ERROR IN CONTINUITY, PERCENT =\s*(\S+)", s); a = re.findall(r"ERROR IN CONTINUITY PERCENT =\s*(\S+)", s)
    return (float(m[-1]) if m else None, float(a[-1]) if a else None)
rows = []
for f in sorted(glob.glob(f"{R}/{ta}.*.txt")):
    n = os.path.basename(f)[len(ta) + 1:-4]
    try: A = get(ta, n); B = get(tb, n)
    except FileNotFoundError: continue
    if None in A or None in B: continue
    rows.append((n, A[0], A[1] / 10, B[0], B[1]))
ok = [r for r in rows if abs(r[1]) < 5]
print(f"{len(rows)} decks print both checks; {len(ok)} have |main| < 5%; main changed in {sum(1 for r in rows if abs(r[1]-r[3]) > 0.005)}")
for lab, i in (("before", 2), ("after", 4)):
    g = [abs(r[i] - r[1]) for r in ok]
    print(f"  {lab}: |alt - main| median {statistics.median(g):.3f} pt; within 0.1 pt {sum(x <= 0.1 for x in g)}, within 1 pt {sum(x <= 1 for x in g)}, over 10 pts {sum(x > 10 for x in g)}")
print("  closer to main after:", sum(1 for r in ok if abs(r[4]-r[1]) < abs(r[2]-r[1]) - 0.01), "; further:", sum(1 for r in ok if abs(r[4]-r[1]) > abs(r[2]-r[1]) + 0.01))
for r in sorted(ok, key=lambda r: -abs(r[4] - r[1]))[:4]: print("   largest gap after: %-24s main %.2f  alt %.2f -> %.2f" % (r[0], r[1], r[2], r[4]))
