"""Extran gated orifices (F4, head-dependent): a storage junction filled by a storm drains through
one side orifice whose opening follows the depth at junction 1. Rectangular (NKLASS 23) and
circular (21) gates of the same full area, and fixed (3, 1) controls."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "extran"))
from xdeck import deck
def make(name, kind, gate=True):
    J = [(1, 140.0, 100.0, 0.0, 0.0), (2, 135.0, 95.0, 0.0, 0.0), (3, 130.0, 94.0, 0.0, 0.0)]
    C = [(201, 2, 3, 6.0, 400.0, 0.013, 0, 0, 0)]
    f1 = f"F1 1 2 {kind} 4.0 0.6 0.0 2.0 2.0" if kind in (3, 23) else f"F1 1 2 {kind} 4.0 0.6 0.0 0.0 0.0"
    extra = ["E1 1  140.0  2000.  0", f1]
    if gate: extra.append("F4 1  6.0  1.0  0.5  0.25  0  0")      # open fully at 6 ft, closed (0.5 ft2) at 1 ft
    Q = (1, [(0.0, 0.0), (1.0, 40.0), (3.0, 40.0), (5.0, 0.0), (24.0, 0.0)])
    open(name + ".dat", "w").write(deck(C, J, [3], Q, ntcyc=8640, delt=10.0, prt_j=1, prt_c=201, extra_after_d=extra))
make("G_rect", 23); make("G_circ", 21); make("N_rect", 3, False); make("N_circ", 1, False)
