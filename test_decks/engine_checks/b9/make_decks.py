"""Extran B9 flow file (WRTFLOW), ASCII and binary.

Three 2 ft pipes from xdeck.chain(); inflow triangle 0 -> 20 cfs at 1 h -> 0 at 2 h.
Run 24 h at 10 s from 1994-01-01; run.sh also starts bin_all at 23:55 on 1996-12-31 and 1995-12-31.
B9: conduit 103, every 30 steps (5 min); FLOWMIN -1 writes every interval, 1.0 only wet ones.
"""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'extran'))
from xdeck import deck, chain

C, J, O, Q = chain()
for name, ifinter, fmin, start in (("asc_all", 30, -1.0, "19940101"), ("asc_wet", 30, 1.0, "19940101"),
                                    ("bin_all", -30, -1.0, "19940101"), ("bin_wet", -30, 1.0, "19940101")):
    t = deck(C, J, O, Q, ntcyc=8640, delt=10.0, prt_c=103, title=f"B9 {name}")
    t = t.replace("19940101", start)
    t = t.replace("BB     0       0    0", f"B9     1        0      {ifinter}      {fmin}     103\nBB     0       0    0")
    open(f"{name}.dat", "w").write(t)
