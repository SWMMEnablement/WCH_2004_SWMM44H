"""Transport lift station (type 20): manhole 1 -> pipe 10 -> lift station 20 (pump DIST cfs, wet well
GEOM1 ft3) -> pipe 30 -> manhole 40. Inflow: 0.5 cfs base plus a triangular storm."""
from tdeck import deck
def lift(name, pump, well, peak=3.0, base=0.5, hours=24, dt=60.0):
    E = [(1, 0, 0, 0, 19, 0.0, 0, 0, 0, 0, 0, 0), (10, 1, 0, 0, 1, 500.0, 2.0, 0.5, 0.013, 0, 1, 0),
         (20, 10, 0, 0, 20, pump, well, 0, 0, 0, 0, 0), (30, 20, 0, 0, 1, 500.0, 2.0, 0.5, 0.013, 0, 1, 0),
         (40, 30, 0, 0, 19, 0, 0, 0, 0, 0, 0, 0)]
    Q = ([1], [(0.0, [base]), (0.5, [base]), (1.5, [peak + base]), (4.0, [base]), (48.0, [base])])
    open(name + ".dat", "w").write(deck(E, Q, ndt=int(hours * 3600 / dt), dt=dt))
lift("L_500", 2.0, 500.0); lift("L_2000", 2.0, 2000.0); lift("L_8000", 4.0, 8000.0)
lift("L_8000_6h", 4.0, 8000.0, hours=6)
