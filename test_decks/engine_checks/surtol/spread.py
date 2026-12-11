# how much each deck's main continuity moves when the surcharge iteration is tightened, per solver
import sys, re, os
R = sys.argv[1]; pairs = [p.split(":") for p in sys.argv[2:]]
def cont(p):
    if not os.path.exists(p): return None
    c = re.findall(r'ERROR IN CONTINUITY, PERCENT\s*=?\s*(-?[\d.]+)', open(p, errors='replace').read())
    return float(c[-1]) if c else None
names = sorted(f[2:-4] for f in os.listdir(R) if f.startswith("s.") and f.endswith(".txt"))
for lab, a, b in pairs:
    mv = wr = bt = n = 0; big = []
    for nm in names:
        x, y = cont(f"{R}/{a}.{nm}.txt"), cont(f"{R}/{b}.{nm}.txt")
        if x is None or y is None: continue
        n += 1
        if abs(y - x) > 1.0:
            mv += 1; wr += abs(y) > abs(x) + 1.0; bt += abs(y) < abs(x) - 1.0; big.append((abs(y) - abs(x), nm, x, y))
    big.sort(reverse=True)
    print(f"{lab}: {n} decks; moved more than 1 point {mv}; worse {wr}; better {bt}; worst: " + "; ".join(f"{nm} {x:.2f}->{y:.2f}" for d, nm, x, y in big[:4]))
