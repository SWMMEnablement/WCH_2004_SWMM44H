"""Extran pipe sediment (BB IPIPESED 1): a 4-ft circular pipe, 3,000 ft at 0.2%, half full of
sediment (SEDEPTH 2 ft), steady inflow, free outfall through a short 6-ft pipe."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "extran"))
from xdeck import deck
for q in (2, 5, 10):
    for sed in (0.0, 2.0):
        J = [(1, 120.0, 100.0, 0.0, 0.0), (2, 115.0, 94.0, 0.0, 0.0), (3, 110.0, 93.9, 0.0, 0.0)]
        C = [(201, 1, 2, 4.0, 3000.0, 0.013, 0, 0, 0), (202, 2, 3, 6.0, 50.0, 0.013, 0, 0, 0)]
        d = deck(C, J, [3], (1, [(0.0, q), (99.0, q)]), ntcyc=4320, delt=10.0, prt_j=1, prt_c=201)
        d = d.replace("BB     0       0    0", "BB     0       0    0    0    1")
        L = d.split("\n")
        for k, l in enumerate(L):
            if l.startswith("C1 201"): L[k] = l + f"  {sed}"
            elif l.startswith("C1 202"): L[k] = l + "  0.0"
        open(f"S_{q}_{int(sed)}.dat", "w").write("\n".join(L))
