"""Read the stock and patched outputs of one test-bank deck and print what a modeller would read:
boxed and alternative continuity, volume to each outfall, volume lost to flooding, and the
maximum flow of every link the report lists (weirs, orifices and pumps get 9xxxx numbers).
usage: python3 compare.py stock.txt patched.txt"""
import re, sys
def parse(path):
    t = open(path, errors="ignore").read(); L = t.splitlines(); r = {"links": {}, "out": {}, "in": {}}
    m = re.search(r"ERROR IN CONTINUITY, PERCENT =\s+(\S+)", t); r["cont"] = m.group(1) if m else "stop"
    m = re.search(r"ERROR IN CONTINUITY PERCENT =\s+(\S+)", t); r["alt"] = m.group(1) if m else "-"
    i = t.rfind("JUNCTION  OUTFLOW, FT3")
    if i > 0:
        for l in t[i:].splitlines()[2:]:
            s = l.split()
            if len(s) != 2: break
            r["out"][s[0]] = float(s[1])
    for k, l in enumerate(L):
        if "NUMBER    (CFS)     (FPS)" in l:
            for m in L[k + 2:k + 60]:
                s = m.split()
                if not s or not s[0].isdigit(): break
                try: r["links"][s[0]] = float(s[4] if s[1] != "UNDEF" else s[4])
                except (ValueError, IndexError): pass
    return r
a, b = parse(sys.argv[1]), parse(sys.argv[2])
print(f"  continuity %          stock {a['cont']:>10}   patched {b['cont']:>10}")
print(f"  alternative check %   stock {a['alt']:>10}   patched {b['alt']:>10}")
for j in sorted(set(a["out"]) | set(b["out"]), key=int):
    print(f"  outflow at {j:>4} ft3    stock {a['out'].get(j, 0):>10.0f}   patched {b['out'].get(j, 0):>10.0f}")
for k in sorted(set(a["links"]) | set(b["links"]), key=int):
    x, y = a["links"].get(k), b["links"].get(k)
    ch = f"{100*(y-x)/abs(x):+.1f}%" if x and y is not None else ""
    print(f"  link {k:>6} max cfs     stock {x if x is not None else '-':>10}   patched {y if y is not None else '-':>10}   {ch}")
