"""Transport SLOP (computation order) with a closed loop of two elements.

main: manhole 1 -> pipe 10 -> manhole 20 -> pipe 30 -> manhole 40 (outlet).
loop: pipe 50 has manhole 60 upstream, and manhole 60 has pipe 50 upstream,
      so neither can be placed in the computation order.
"""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'tstor'))
from tdeck import deck
MH = lambda n, u1=0, u2=0: (n, u1, u2, 0, 19, 0.0, 0, 0, 0, 0, 0, 0)
PIPE = lambda n, u: (n, u, 0, 0, 1, 500.0, 3.0, 0.5, 0.013, 0, 1, 0)
main = [MH(1), PIPE(10, 1), MH(20, 10), PIPE(30, 20), MH(40, 30)]
storm = ([1], [(0.0, [0.0]), (0.5, [0.0]), (1.5, [30.0]), (4.0, [0.0]), (24.0, [0.0])])
open("main.dat", "w").write(deck(main, storm, ndt=288, dt=300.0, prt=[20, 40]))
open("loop.dat", "w").write(deck(main + [PIPE(50, 60), MH(60, 50)], storm, ndt=288, dt=300.0, prt=[20, 40]))
