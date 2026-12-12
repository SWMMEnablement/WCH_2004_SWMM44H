# print the ISOL of each Extran block in a deck
import sys, re
for p in sys.argv[1:]:
    L = open(p, errors="replace").read().replace("\r", "").split("\n"); inx = False; out = []
    for l in L:
        if l.startswith("$"): inx = l.upper().startswith("$EXTRAN"); continue
        if inx and re.match(r"^B0[ ,]", l):
            f = l[2:].split("*")[0].replace(",", " ").split(); out.append(f[0] if f else "0")
    print(p.split("/")[-1].rsplit(".", 1)[0], ",".join(out) or "-")
