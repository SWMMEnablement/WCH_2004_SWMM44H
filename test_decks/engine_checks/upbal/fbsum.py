# sum the fallback residuals logged to unit 87, by type; only the last ROUTE call of each step and conduit counts
import sys, collections
last = {}
for l in open(sys.argv[1]):
    t, typ, m, v = l.split(); last[(t, m)] = (int(typ), float(v))
tot = collections.defaultdict(float); n = collections.Counter()
for (t, m), (typ, v) in last.items(): tot[typ] += v; n[typ] += 1
names = {1: "full-flow", 2: "zero-flow", 3: "previous values"}
print("; ".join(f"{names[k]}: {n[k]} steps, {tot[k]:+.0f} ft3" for k in sorted(tot)) or "no fallback")
