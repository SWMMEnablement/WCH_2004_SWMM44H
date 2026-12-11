# write a copy of a deck with every Extran B0 line's ISOL set (a B0 line is added after the Extran block's first B-line if absent)
import sys, re
src, dst, isol = sys.argv[1], sys.argv[2], sys.argv[3]
L = open(src, errors="replace").read().replace("\r", "").split("\n"); inx = False; seen = False; out = []
for l in L:
    if l.startswith("$"):
        inx = l.upper().startswith("$EXTRAN"); seen = False; out.append(l); continue
    if inx and re.match(r"^B0[ ,]", l):
        f = l[2:].split("*")[0].replace(",", " ").split() or ["0"]
        f[0] = isol; l = "B0 " + "  ".join(f); seen = True
    elif inx and not seen and re.match(r"^B1[ ,]", l):
        out.append("B0 " + isol); seen = True
    out.append(l)
open(dst, "w").write("\n".join(out))
