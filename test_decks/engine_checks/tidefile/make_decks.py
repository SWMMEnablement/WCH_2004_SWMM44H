"""Extran boundary type 6 (NTIDE 6): the outfall stage read from an ASCII file on NSCRAT(5).
Same network as engine/tide (1 cfs through 2,000 ft of 6-ft pipe to outfall junction 2), 48 h at 30 s
from 1 Jan 1994. The file gives a 12.4-h tide, 95 +/- 3 ft, hourly for three days; the same series
as NTIDE 5 (J3/J4 time series in hours) is the reference."""
import sys, os, math
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "extran"))
from xdeck import deck
obs = [(t, round(95.0 + 3.0*math.cos(2*math.pi*t/12.4), 3)) for t in range(0, 73)]
with open("TIDE6.TXT", "w") as f:
    f.write("1 0\n2\n")
    for t, y in obs:
        f.write(f"1994 1 {1 + t // 24} {t % 24}.0 {y}\n")
def make(name, jlines, mm=None):
    J = [(1, 110.0, 100.0, 0.0, 0.0), (2, 110.0, 90.0, 0.0, 0.0)]
    C = [(101, 1, 2, 6.0, 2000.0, 0.013, 0, 0, 0)]
    d = deck(C, J, [2], (1, [(0.0, 1.0), (99.0, 1.0)]), ntcyc=5760, delt=30.0, prt_j=2, prt_c=101)
    d = d.replace("J1   1\n", "\n".join(jlines) + "\n").replace("B1   5760  30.0   0.0   1    5760    1", "B1   5760  30.0   0.0   1    5760    10")
    if mm:
        d = d.replace("MM   4       1          2          3          4", mm)
        d = d.replace("@              3                        'scrat3.sav'", "@              3                        'scrat3.sav'\n@             15                        'TIDE6.TXT'")
    open(name + ".dat", "w").write(d)
make("N6_file", ["J1   6"], mm="MM   5       1          2          3          4         15")
pts = [p for p in obs if p[0] <= 48]
J4 = ["J4  " + "  ".join(f"{t:.1f} {y}" for t, y in pts[i:i + 5]) for i in range(0, len(pts), 5)]
make("N5_series", ["J1   5", f"J3   0   {len(pts)}   1   0.0"] + J4)
