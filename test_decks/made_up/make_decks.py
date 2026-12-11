"""Made-up SWMM 4.4H Extran test models (US units), each a small but realistic network built
around one device that a finding is about. Storms are 6-hour triangular hydrographs.

T1  combined-sewer overflow chamber: transverse weir with 2 end contractions (finding 14);
    T1_ctl is the same with ENDCON 0
T2  relief sewer discharging to a creek through a flap-gated weir; the creek floods back (15)
T3  detention pond, stage-area table of 2 points (T3) and 11 points (T3_11), orifice + spillway (29, 30)
T4  the same pond as a power function, coefficient in ft2 (T4_ft2) and in acres (T4_ac) (31)
T5  lift station with a type 1 wet well, ISOL 0 (T5_x) and ISOL 2 (T5_z), well 400 ft3 at start (32-34)
T6  in-line type 2 pump draining a small wet well after the storm (35)
"""
import sys, os
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from xdeck import deck

def storm(peak, start=0.5, rise=1.5, fall=4.5, base=0.0, end=12.0):
    return [(0.0, base), (start, base), (start + rise, peak), (start + rise + fall, base), (end, base)]

def interp(pts, t):
    for (t0, q0), (t1, q1) in zip(pts, pts[1:]):
        if t0 <= t <= t1:
            return q0 if t1 == t0 else q0 + (q1 - q0) * (t - t0) / (t1 - t0)
    return pts[-1][1]

def multi(series):   # series: {junction: list of (t, q)}; rows on the union of the times
    js = list(series); ts = sorted({t for j in js for t, _ in series[j]})
    return (js, [(t, [round(interp(series[j], t), 3) for j in js]) for t in ts])

def write(name, C, J, O, inflows, extra, hours=12, delt=10.0, isol=0, prt_j=None, prt_c=None):
    open(name + ".dat", "w").write(deck(C, J, O, None, ntcyc=int(hours * 3600 / delt), delt=delt, isol=isol,
         title=name + " swmm4-lean test bank", prt_j=prt_j, prt_c=prt_c, extra_after_d=extra, inflows=inflows))

# T1: interceptor 10-11-12-13-14 to the plant (15); overflow weir at chamber 12 to the river 20-21
def t1(name, endcon):
    J = [(10, 120.0, 108.0, 0.0, 0.0), (11, 118.0, 106.0, 0.0, 0.0), (12, 116.0, 104.0, 0.0, 0.0),
         (13, 114.0, 102.0, 0.0, 0.0), (14, 112.0, 100.0, 0.0, 0.0), (15, 110.0, 98.0, 0.0, 0.0),
         (20, 112.0, 100.0, 0.0, 0.0), (21, 110.0, 98.0, 0.0, 0.0)]
    C = [(110, 10, 11, 4.0, 600.0, 0.013, 0, 0, 0), (111, 11, 12, 4.0, 600.0, 0.013, 0, 0, 0),
         (112, 12, 13, 2.0, 500.0, 0.013, 0, 0, 0), (113, 13, 14, 2.0, 500.0, 0.013, 0, 0, 0),
         (114, 14, 15, 2.0, 500.0, 0.013, 0, 0, 0), (120, 20, 21, 6.0, 400.0, 0.015, 0, 0, 0)]
    G = [f"G1  12  20  1  2.0  12.0  6.0  3.33  0  {endcon}  0.0  0.0"]
    write(name, C, J, [15, 21], multi({10: storm(60.0, base=3.0), 11: storm(25.0, base=1.0)}), G, prt_j=12, prt_c=112)
t1("T1", 2); t1("T1_ctl", 0)

# T2: sewer 30-31-33 to the plant; relief chamber 30 spills through a flap-gated weir to creek 40-41-42.
# A creek flood from upstream (junction 40) arrives after the sewer peak and backs up to the weir.
J = [(30, 115.0, 100.0, 0.0, 0.0), (31, 114.0, 99.0, 0.0, 0.0), (33, 113.0, 98.0, 0.0, 0.0),
     (40, 115.0, 99.0, 0.0, 0.0), (41, 113.0, 98.5, 0.0, 0.0), (42, 110.0, 97.0, 0.0, 0.0)]
C = [(301, 30, 31, 2.0, 500.0, 0.013, 0, 0, 0), (302, 31, 33, 2.0, 500.0, 0.013, 0, 0, 0),
     (401, 40, 41, 8.0, 800.0, 0.030, 0, 0, 0), (402, 41, 42, 8.0, 2000.0, 0.030, 0, 0, 0)]
G = ["G1  30  41  2  2.0  10.0  8.0  3.33  0  0  0.0  0.0"]
write("T2", C, J, [33, 42], multi({30: storm(30.0, start=0.5, base=1.0), 40: storm(220.0, start=2.0, rise=2.0, fall=5.0, base=5.0)}), G, prt_j=30, prt_c=301)

# T3 / T4: pond 50 (invert 100, top 110), area 0.5 ac at the bottom rising to 2.5 ac at 10 ft;
# outlet: 2 ft2 side orifice to 51, spillway weir (crest 7 ft, 20 ft long) to 51; 51-52 to the creek.
def pond(name, e, hours=12):
    J = [(49, 112.0, 101.0, 0.0, 0.0), (50, 110.0, 100.0, 0.0, 0.0), (51, 106.0, 96.0, 0.0, 0.0), (52, 104.0, 95.0, 0.0, 0.0)]
    C = [(490, 49, 50, 5.0, 300.0, 0.013, 0, 0, 0), (510, 51, 52, 5.0, 300.0, 0.013, 0, 0, 0)]
    X = e + ["F1  50  51  1  2.0  0.6  0.0  0.0  0.0", "G1  50  51  1  7.0  10.0  20.0  3.33  0  0  0.0  0.0"]
    write(name, C, J, [52], multi({49: storm(80.0, base=0.5), 50: storm(10.0, base=0.0)}), X, hours=hours, prt_j=50, prt_c=490)
def table(n):
    pts = []
    for k in range(n):
        y = 10.0 * k / (n - 1); a = 0.5 + 0.2 * y
        pts.append(f"{a:.4f}  {y:.3f}")
    return ["E1  50  110.0  -1.  " + str(n), "E2  " + "  ".join(pts)]
pond("T3", table(2)); pond("T3_11", table(11))
# power function, A = coef * y^exp + AMEN: 0.2 ac/ft = 8712 ft2/ft, exponent 1 (the 0.5 ac floor is
# left out, so T4 holds less than T3 at the same depth; T4 is compared only with itself)
pond("T4_ft2", ["E1  50  110.0  -1.  -2", "E2  8712.  1.0"])
pond("T4_ac", ["E1  50  110.0  -1.  -2", "E2  0.2  1.0"])

# T5: three subdivisions drain by gravity (60-61-62) into the off-line wet well at 63 (type 1 pump);
# force main to 64, gravity 64-65 to the plant.
def t5(name, isol):
    J = [(60, 120.0, 110.0, 0.0, 0.0), (61, 118.0, 108.0, 0.0, 0.0), (62, 116.0, 106.0, 0.0, 0.0),
         (63, 116.0, 100.0, 0.0, 0.0), (64, 125.0, 118.0, 0.0, 0.0), (65, 123.0, 116.0, 0.0, 0.0)]
    C = [(600, 60, 61, 1.5, 400.0, 0.013, 0, 0, 0), (610, 61, 62, 1.5, 400.0, 0.013, 0, 0, 0),
         (620, 62, 63, 1.5, 400.0, 0.013, 0, 0, 0), (640, 64, 65, 2.0, 400.0, 0.013, 0, 0, 0)]
    H = ["H1 1  63 64   1.0  3.0  5.0   300.  800.  1500.   400.0"]
    write(name, C, J, [65], multi({60: storm(2.0, base=0.3), 61: storm(1.5, base=0.2), 62: storm(1.0, base=0.2)}), H, isol=isol, prt_j=62, prt_c=620)
t5("T5_x", 0); t5("T5_z", 2)

# T6: in-line type 2 pump at a 150 ft2 wet well 70, rate 1 / 3 / 6 cfs below 2 / 4 / above 4 ft
J = [(69, 115.0, 102.0, 0.0, 0.0), (70, 115.0, 100.0, 0.0, 0.0), (71, 122.0, 115.0, 0.0, 0.0), (72, 120.0, 113.0, 0.0, 0.0)]
C = [(690, 69, 70, 2.0, 400.0, 0.013, 0, 0, 0), (710, 71, 72, 2.0, 400.0, 0.013, 0, 0, 0)]
X = ["E1  70  115.0  150.  0", "H1 2  70 71   1.0  3.0  6.0   2.0  4.0"]
write("T6", C, J, [72], multi({69: storm(5.0, base=0.0)}), X, prt_j=70, prt_c=690)
