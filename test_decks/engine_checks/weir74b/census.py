import sys, re, glob, os
R = sys.argv[1]; a, b = sys.argv[2], sys.argv[3]
def cont(t):
    return [float(x) for x in re.findall(r'ERROR IN CONTINUITY, PERCENT\s*=?\s*(-?[\d.]+)', t)]
def weirs(t):
    return 'WEIR' in t.upper()
same = diff = 0; rows = []
for f in sorted(glob.glob(f"{R}/{a}.*.txt")):
    n = f[len(R)+len(a)+2:-4]; g = f"{R}/{b}.{n}.txt"
    if not os.path.exists(g): continue
    ta = open(f, errors='replace').read(); tb = open(g, errors='replace').read()
    # drop date/time stamps
    strip = lambda t: re.sub(r'Time\.\.\..*|Date\.\.\..*|Elapsed.*', '', t)
    if strip(ta) == strip(tb): same += 1; continue
    diff += 1; ca, cb = cont(ta), cont(tb)
    rows.append((n, ca[-1] if ca else None, cb[-1] if cb else None, len(ta.splitlines()), len(tb.splitlines())))
print(f"identical {same}, changed {diff}")
for r in rows: print("%-40s %8s -> %8s   lines %d/%d" % r)
