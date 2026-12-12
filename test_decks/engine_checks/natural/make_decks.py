"""Transport natural channel (type 16, HEC-2 GR points) against the same trapezoid as type 13:
bottom 4 ft, side slopes 2H:1V, 3 ft deep, n 0.013, 1,000 ft at 0.2%. Inflow rises to 150 cfs
(about 0.7 of full) over 4 h and falls over 4 h; 1-min steps. IDETAIL 0 and 1."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "tstor"))
from tdeck import deck
Q = ([1], [(0.0, [0.5]), (4.0, [150.0]), (8.0, [0.5]), (12.0, [0.5])])
def mk(name, conduit, sect=(), idetail=None):
    E = [(1, 0, 0, 0, 19, 0.0, 0, 0, 0, 0, 0, 0), conduit, (20, 10, 0, 0, 19, 0, 0, 0, 0, 0, 0, 0)]
    d = deck(E, Q, ndt=720, dt=60.0, storage=[list(sect)] if sect else ())
    if idetail is not None: d = d.replace("B0       0     0      0      0", f"B0       0     0      0      0     {idetail}")
    open(name + ".dat", "w").write(d)
mk("TRAP13", (10, 1, 0, 0, 13, 1000.0, 3.0, 0.2, 0.013, 4.0, 1, 0.5))
GR = ["E2  0.013  0.013  0.013", "E3  91   4   0.0   16.0   0.0   0.0   1000.0   0.0   0.0",
      "E4  103.0  0.0  100.0  6.0  100.0  10.0  103.0  16.0"]
mk("NAT16", (10, 1, 0, 0, 16, 1000.0, 0.0, 0.2, 0.0, 0.0, 91, 0.0), GR, 0)
mk("NAT16d", (10, 1, 0, 0, 16, 1000.0, 0.0, 0.2, 0.0, 0.0, 91, 0.0), GR, 1)
