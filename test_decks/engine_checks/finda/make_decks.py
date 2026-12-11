"""One Transport deck per shape 1 to 13 (as engine/psi), inflow rising to about 1.3 Qfull and back."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "tstor"))
from tdeck import deck
SH = {1: (3, 0, 0), 2: (3, 4, 0), 3: (3, 0, 0), 4: (3, 0, 0), 5: (3, 0, 0), 6: (3, 0, 0), 7: (3, 0, 0), 8: (3, 0, 0),
      9: (3, 0, 0), 10: (2, 4, 0), 11: (4, 4, 1), 12: (3, 4, 3), 13: (3, 4, 0.5)}
QP = {1: 50, 2: 120, 3: 35, 4: 55, 5: 55, 6: 50, 7: 55, 8: 50, 9: 70, 10: 110, 11: 120, 12: 140, 13: 200}
for t, (g1, g2, g3) in SH.items():
    E = [(1, 0, 0, 0, 19, 0.0, 0, 0, 0, 0, 0, 0), (10, 1, 0, 0, t, 1000.0, float(g1), 0.2, 0.013, float(g2), 1, float(g3)),
         (20, 10, 0, 0, 19, 0, 0, 0, 0, 0, 0, 0)]
    open(f"T{t}.dat", "w").write(deck(E, ([1], [(0.0, [0.01]), (4.0, [QP[t]]), (8.0, [0.01]), (12.0, [0.01])]), ndt=720, dt=60.0))
