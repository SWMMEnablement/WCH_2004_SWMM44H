"""Pipe chains for NHEAD's IM2 depth correction (M2 and S2 profiles).

mildsteep: a 2 ft pipe at slope 0.002, then three 2 ft pipes at slope 0.02,
           400 ft each, free outfall; the break in slope puts critical depth at
           junction 2, so pipe 102 carries an S2 drawdown.
steepmild: three steep pipes, then a mild one into a free outfall; the outfall
           end draws the mild pipe down to critical depth (an M2 profile).
drop:      steepmild with a 0.5 ft drop at the downstream end of pipe 102,
           so NHEAD calls DEPTHX for 102 and nowhere else.
Inflow at junction 1: triangle to 6 cfs at 1 h, back to zero at 2 h.
Each deck is written with IM2 = 0 and IM2 = 1.
"""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'extran'))
from xdeck import deck

def chain(slopes, drops=()):
    J, z = [], 110.0
    for k in range(len(slopes) + 1):
        J.append((k + 1, z + 10.0, round(z, 3), 0.0, 0.0))
        if k < len(slopes):
            z -= 400.0 * slopes[k] + (drops[k] if k < len(drops) else 0.0)
    C = [(101 + k, k + 1, k + 2, 2.0, 400.0, 0.013, 0, 0, 0) for k in range(len(slopes))]
    Q = (1, [(0.0, 0.0), (1.0, 6.0), (2.0, 0.0), (99.0, 0.0)])
    return C, J, [len(slopes) + 1], Q

for name, sl, pc, dr in (("mildsteep", (0.002, 0.02, 0.02, 0.02), 102, ()),
                         ("steepmild", (0.02, 0.02, 0.02, 0.002), 104, ()),
                         ("drop", (0.02, 0.02, 0.02, 0.002), 104, (0.0, 0.5))):
    C, J, O, Q = chain(sl, dr)
    for im2 in (0, 1):
        t = deck(C, J, O, Q, ntcyc=1440, delt=5.0, prt_j=2, prt_c=pc,
                 title=f"{name} chain IM2 {im2}")
        if dr:
            t = t.replace("C1 102 2 3  0.   1    0.0   2.0  0.0   400.0  0.0 0.0",
                          "C1 102 2 3  0.   1    0.0   2.0  0.0   400.0  0.0 0.5")
        t = t.replace("BB     0       0    0", f"BB     0       0    0    {im2}    0")
        open(f"{name}{im2}.dat", "w").write(t)
