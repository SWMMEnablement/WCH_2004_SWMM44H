"""Outfall water surface (junction 2) of two Extran reports, step by step: max difference."""
import sys, re
def hgl(fn):
    t = open(fn, errors="ignore").read(); i = t.find("T i m e  H i s t o r y  o f  t h e  H. G. L."); rows = []
    for l in t[i:].splitlines():
        m = re.match(r"^\s+(\d+):\s*(\d+):\s*(\d+)\s+([-\d.]+)", l)
        if m: rows.append((int(m.group(1)) + int(m.group(2))/60 + int(m.group(3))/3600, float(m.group(4))))
        elif rows and "Time History of Flow" in l: break
    return rows
a, b = hgl(sys.argv[1]), hgl(sys.argv[2])
if not a or not b: print("no water-surface output (run stopped)"); sys.exit()
d = max((abs(x[1] - y[1]), x[0]) for x, y in zip(a, b))
print(f"{len(a)} steps; largest difference {d[0]:.3f} ft at {d[1]:.2f} h")
