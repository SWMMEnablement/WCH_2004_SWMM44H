"""The shipped linked-DO deck (TransWQ/TRANSWQtestDOC.TXT) in US units and the same system in SI.

Conversions (guide's bracketed units): METRIC 1 on B1; GNU ft2/s -> m2/s; TRIBA ac -> ha;
manhole constant inflow cfs -> cms; conduit length, depth and bottom width ft -> m (slope %,
Manning n and side slope unchanged); VSETL ft/day -> m/day; TADEF, TWDEF F -> C; WINDDEF ft/s -> m/s.
"""
import re, sys
FT, CFS, AC = 0.3048, 0.028316847, 0.40468564
s = open(sys.argv[1]).read().replace("\r", "")
open("US.dat", "w").write(s)
L = s.split("\n")
out = []
for l in L:
    t = l.split()
    if l.startswith("B1 "):
        t[10] = "1"; l = "B1  " + "  ".join(t[1:])
    elif l.startswith("B2 "):
        t[5] = "%.6e" % (float(t[5]) * FT * FT); t[6] = "%.4f" % (float(t[6]) * AC); l = "B2 " + "  ".join(t[1:])
    elif l.startswith("E1 ") and t[5] == "19" and float(t[6]) > 0:
        t[6] = "%.7f" % (float(t[6]) * CFS); l = " ".join(t)
    elif l.startswith("E1 ") and t[5] == "13":
        for k in (6, 7, 10):  # DIST, GEOM1 (depth), GEOM2 (bottom width)
            t[k] = "%.4f" % (float(t[k]) * FT)
        l = " ".join(t)
    elif l.startswith("F1 ") and len(t) >= 20:
        t[-2] = "%.4f" % (float(t[-2]) * FT); l = " ".join(t)
    elif l.startswith("F3 "):
        t[7] = "%.4f" % ((float(t[7]) - 32) / 1.8); t[8] = "%.4f" % ((float(t[8]) - 32) / 1.8)
        t[9] = "%.4f" % (float(t[9]) * FT); l = " ".join(t)
    out.append(l)
open("SI.dat", "w").write("\n".join(out))
