# per conduit: sum of the four-point box residual (ft3) over the run, last ROUTE call of each step
import sys, collections
last = {}
for l in open(sys.argv[1]):
    f = l.split(); last[(f[0], int(f[1]))] = float(f[2])
tot = collections.defaultdict(float)
for (t, m), v in last.items(): tot[m] += v
print("; ".join(f"conduit {m}: {v:+.1f} ft3" for m, v in sorted(tot.items())), "| total %+.1f" % sum(tot.values()))
