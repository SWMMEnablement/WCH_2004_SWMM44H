"""EarthInfo ASCII rain files (IFORM 9: 15-min, IFORM 10: hourly) taken from the samples printed at
the end of the Rain guide (RAIN.doc.txt): Yaquina Bay, Oregon, station 9581, 1-7 Nov 1980 (no 4 Nov),
and Eugene, Oregon, station 2709, 1-9 Jan 1970. The processed files (IFORM 11, 12) are the ones the
IFORM 9 and 10 runs write to NSCRAT(3)."""
import sys, re
doc = open(sys.argv[1], errors="ignore").read().replace("\r", "").split("\n")
def block(tag):
    i = next(k for k, l in enumerate(doc) if l.startswith("* " + tag))
    out = []
    for l in doc[i + 1:]:
        if l.startswith("*OR,"): out.append(l[1:])
        elif out and not l.startswith("*OR"): break
    return out
yb, eu = block("IFORM = 9,"), block("IFORM = 10,")
open("YAQUINA.TXT", "w").write("\n".join(yb) + "\n"); open("EUGENE.TXT", "w").write("\n".join(eu) + "\n")
tot = lambda L: sum(float(l.rstrip(",").split(",")[-1] or 0) for l in L)
print("Yaquina Bay: %d days, daily totals sum %.2f in; Eugene: %d days, %.2f in" % (len(yb), tot(yb), len(eu), tot(eu)))
def deck(name, dat, iform, ista, save):
    s = ["SW    1      8       9", "MM   7       1         2          3        10         11        12       13",
         f"@             8                       '{dat}'", f"@             9                       '{name}.INT'",
         f"@             3                       '{save}'",
         "$RAIN", f"A1  ' EarthInfo {name}'", "A1  ' swmm4-lean engine/earthinfo'", "B0   1       1      0",
         f"B1   {iform}   {ista}    1      0       0     1   1  6  50     0  0.4  1111", "$ENDPROGRAM"]
    open(name + ".dat", "w").write("\n".join(s) + "\n")
deck("YB9", "YAQUINA.TXT", 9, 9581, "YB_PROC.TXT"); deck("EU10", "EUGENE.TXT", 10, 2709, "EU_PROC.TXT")
deck("YB11", "YB_PROC.TXT", 11, 9581, "YB_NONE.TXT"); deck("EU12", "EU_PROC.TXT", 12, 2709, "EU_NONE.TXT")
