"""Compare stock (s) and all-patched (p) runs of the January 2003 example decks.
For each deck: did each run end normally; every continuity/error check line; and the largest
relative change among the numbers of each printed summary table a modeller reads (Extran
junction/conduit summaries, Transport and Runoff peaks). Writes table.tsv and prints a summary."""
import re, sys, os, glob, statistics as st
R = sys.argv[1]
skip = re.compile(r"Date|Time\.\.\.|Elapsed|output file|input file|\d\d:\d\d:\d\d|CPU|seconds of", re.I)
chk = re.compile(r"ERROR IN CONTINUITY|[Cc]ontinuity error|^ *Error *\.|PERCENT ERROR|Percent flow|Percent quality|continuity error")
def load(t, n):
    p = os.path.join(R, f"{t}.{n}.txt")
    return open(p, errors="ignore").read().splitlines() if os.path.exists(p) else []
def checks(L):
    out = []
    for l in L:
        if chk.search(l) and not skip.search(l):
            m = re.findall(r"-?\d+\.\d+", l)
            if m: out.append(float(m[-1]))
    return out
num = re.compile(r"-?\d+\.\d*(?:E[+-]\d+)?")
def tables(L):
    """numbers of lines that start with an element id inside summary tables"""
    rows = []; on = False
    for l in L:
        u = l.upper()
        if "SUMMARY STATISTICS" in u or "MAXIMUM" in u and ("COMPUTED" in u or "JUNCTION" in u): on = True; continue
        if on and l.strip() == "": continue
        if on and re.match(r"^\s*\d+\s", l):
            rows.append([float(x) for x in num.findall(l)])
        elif on and re.match(r"^\s*[A-Za-z*=]", l) and rows and not l.strip().startswith("-"): on = False
    return rows
names = sorted(set(os.path.basename(p)[2:-4] for p in glob.glob(os.path.join(R, "s.*.txt"))))
rc = {}
for t in "sp":
    for l in open(os.path.join(R, f"{t}.rc")):
        n, c = l.split(); rc[(t, n)] = int(c)
out = open("table.tsv", "w"); out.write("deck\tblocks\trc_stock\trc_patch\tends_stock\tends_patch\tchecks_stock\tchecks_patch\tlines_differ\tvalues\tmax_rel_change\tn_over_1pct\n")
summary = []
for n in names:
    A, B = load("s", n), load("p", n)
    blocks = " ".join(sorted(set(m.group(0) for l in A for m in [re.match(r"^ *#*\s*Entry made to the (\w+)", l)] if m)))
    ea = sum("ended normally" in l for l in A); eb = sum("ended normally" in l for l in B)
    ca, cb = checks(A), checks(B)
    la = [l for l in A if not skip.search(l)]; lb = [l for l in B if not skip.search(l)]
    diff = sum(1 for x, y in zip(la, lb) if x != y) + abs(len(la) - len(lb))
    ta, tb = tables(A), tables(B); rel = []
    for x, y in zip(ta, tb):
        for a, b in zip(x, y):
            if abs(a) > 1e-3: rel.append(abs(b - a) / abs(a))
    mx = max(rel) if rel else 0.0
    out.write(f"{n}\t{blocks}\t{rc[('s',n)]}\t{rc[('p',n)]}\t{ea}\t{eb}\t{' '.join(map(str,ca))}\t{' '.join(map(str,cb))}\t{diff}\t{len(rel)}\t{mx:.4f}\t{sum(r>0.01 for r in rel)}\n")
    summary.append((n, ea, eb, ca, cb, diff, mx, len(rel), sum(r > 0.01 for r in rel)))
out.close()
ran = [s for s in summary if s[1] > 0]
print(f"decks {len(summary)}; ended normally: stock {sum(s[1]>0 for s in summary)}, patched {sum(s[2]>0 for s in summary)}; both {sum(s[1]>0 and s[2]>0 for s in summary)}")
same = [s for s in ran if s[5] == 0]
print(f"of those that ran on stock: identical output {len(same)}; output differs {len(ran)-len(same)}")
moved = sorted([s for s in ran if s[6] > 0.01], key=lambda s: -s[6])
print(f"decks with a summary-table value moving more than 1%: {len(moved)}")
for s in moved[:40]:
    print(f"  {s[0]:34s} largest {100*s[6]:7.1f}%  ({s[8]} of {s[7]} values >1%)  checks {s[3][:3]} -> {s[4][:3]}")
cm = [s for s in ran if s[3] != s[4]]
print(f"decks whose continuity checks change: {len(cm)}")
for s in sorted(cm, key=lambda s: -max([abs(a-b) for a,b in zip(s[3],s[4])] or [0]))[:40]:
    print(f"  {s[0]:34s} {s[3][:4]} -> {s[4][:4]}")
