"""One Transport deck per conduit shape: manhole 1 -> conduit 10 -> manhole 20, inflow rising from
0.01 cfs to about 1.3 times the conduit's full flow and back, so PSI is called over the whole range."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "tstor"))
from tdeck import deck
SHAPES = {1: (3.0, 0, 0), 2: (3.0, 4.0, 0), 10: (2.0, 4.0, 0), 11: (4.0, 4.0, 1.0), 12: (3.0, 4.0, 3.0), 13: (3.0, 4.0, 0.5)}
QPEAK = {1: 50.0, 2: 120.0, 10: 110.0, 11: 120.0, 12: 140.0, 13: 200.0}
for t, (g1, g2, g3) in SHAPES.items():
    E = [(1, 0, 0, 0, 19, 0.0, 0, 0, 0, 0, 0, 0), (10, 1, 0, 0, t, 1000.0, g1, 0.2, 0.013, g2, 1, g3),
         (20, 10, 0, 0, 19, 0, 0, 0, 0, 0, 0, 0)]
    Q = ([1], [(0.0, [0.01]), (4.0, [QPEAK[t]]), (8.0, [0.01]), (12.0, [0.01])])
    open(f"T{t}.dat", "w").write(deck(E, Q, ndt=720, dt=60.0))
