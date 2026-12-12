"""Per-step water ledger from fort.85 (TIME, system volume, cumulative inflow, cumulative outflow,
Y and YO of junction 30, JCHECK, IT): water that entered in a step but is neither out nor stored,
grouped by the state of junction 30 at the end of the step. YCROWN of junction 30 is 1.92 ft."""
import sys
rows = [l.split() for l in open(sys.argv[1])]
prev = None; total = 0.0; by = {}; big = []
for r in rows:
    t, v, qi, qo, y, yo = map(float, r[:6]); jc = r[6][0]
    if prev:
        d = (qi - prev[2]) - (qo - prev[3]) - (v - prev[1]); total += d
        state = ("surcharged" if jc == "*" else "free") + (", held at the crown" if abs(y - 1.92) < 1e-3 and abs(yo - 1.92) < 1e-3 else (", above 13 ft" if y > 13 else ""))
        by[state] = by.get(state, 0.0) + d; big.append((d, t, y, yo, jc))
    prev = (t, v, qi, qo)
print("steps %d, water unaccounted %.0f ft3" % (len(big), total))
for k, v in sorted(by.items(), key=lambda kv: -abs(kv[1])): print("  junction 30 %-34s %10.0f ft3" % (k, v))
for d in sorted(big, key=lambda x: -abs(x[0]))[:3]: print("  largest: %.0f s, %.1f ft3, depth %.4f from %.4f" % (d[1], d[0], d[2], d[3]))
