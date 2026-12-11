"""Transport flow continuity, run by run, between two tags in a runone.sh results folder."""
import glob, re, os, sys, statistics
R, ta, tb = sys.argv[1:4]
cont = lambda f: [float(x) for x in re.findall(r"Percent flow continuity error\.+\s*(\S+)", open(f, errors="ignore").read(), re.I)]
rows = []
for f in sorted(glob.glob(f"{R}/{ta}.*.txt")):
    n = os.path.basename(f)[len(ta) + 1:-4]; g = f"{R}/{tb}.{n}.txt"
    if not os.path.exists(g): continue
    a, b = cont(f), cont(g)
    if a and len(a) == len(b): rows += [(n, i, x, y) for i, (x, y) in enumerate(zip(a, b))]
ch = [r for r in rows if abs(r[2] - r[3]) > 0.0005]
print(f"{len(rows)} Transport runs; changed {len(ch)}: closer to zero {sum(1 for r in ch if abs(r[3]) < abs(r[2]))}, further {sum(1 for r in ch if abs(r[3]) > abs(r[2]))}")
print("median |error| %.3f -> %.3f" % (statistics.median(abs(r[2]) for r in rows), statistics.median(abs(r[3]) for r in rows)))
for r in sorted(ch, key=lambda r: -abs(r[2] - r[3]))[:8]: print("  %-10s run %d: %.3f -> %.3f" % r)
