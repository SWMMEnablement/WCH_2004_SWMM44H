# write a copy of a deck with ITMAX and SURTOL on the Extran B2 line replaced; SURTOL '/10' divides the deck's own value
import sys, re
src, dst, itmax, surtol = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4]
L = open(src, errors="replace").read().replace("\r", "").split("\n"); inx = False; done = 0
for i, l in enumerate(L):
    if l.startswith("$"):
        inx = l.upper().startswith("$EXTRAN")
        continue
    if inx and re.match(r"^B2[ ,]", l):
        body = l[2:].split("*")[0]; f = body.replace(",", " ").split()
        while len(f) < 5: f.append({0: "0", 1: "0", 2: "0", 3: "30", 4: "0.05"}[len(f)])
        f[3] = itmax
        f[4] = surtol if not surtol.startswith("/") else "%g" % (float(f[4]) / float(surtol[1:]))
        L[i] = "B2 " + "  ".join(f); done += 1
open(dst, "w").write("\n".join(L))
print(done)
