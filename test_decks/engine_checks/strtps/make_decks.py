"""Stage 24: made-up plug-flow detention decks with a particle-size distribution
(IPART 1, NVS 0), once in US units and once the same tank in SI, to test STRT's
settling-velocity step (STRT.FOR labels 6470 to 6580)."""
import sys
FT, CFS, AC = 0.3048, 0.0283168, 0.404686
def deck(si):
    m = 1 if si else 0
    L = lambda x: x*FT if si else x            # ft -> m
    A = lambda x: x*FT*FT if si else x         # ft2 -> m2
    Q = lambda x: x*CFS if si else x           # cfs -> m3/s
    T = 15.556 if si else 60.0                 # waste temperature, C or F
    c1 = 66.66*CFS/FT**1.5 if si else 66.66    # Q = C1*D^1.5
    hy = [(0,0),(1,60),(3,60),(5,0),(10,0)]
    s = ["SW    1      0       9", "MM   7       1         2          3        10         11        12       13",
         "$STORAGE",
         "A1  'Made-up plug-flow tank with a particle-size distribution'",
         "A1  '%s units, stage 24 settling-velocity test'" % ("SI" if si else "US"),
         "B1    1     60  600    60.0    1     1      0    %d      %.3f" % (m, 165*AC if si else 165.0),
         "C1  19731128     0.00          0         10         1",
         "C2  731128    731128",
         "D1  .1   .1  .15  .25   .3  .6  .6  .7  .6   .4   .1  .1",
         "E1   1    0      1   'TSS '  'mg/l '",
         "E2   0   3",
         "E3   10. 50.  50. 200.  200. 1000.",
         "E4   2.65 2.65 2.65",
         "E5   " + " ".join(["%.3f" % T]*12),
         "E6   0.3 0.4 0.3",
         "F1    ' TANK'",
         "F2       1      %.4f       0.0             100       100       200" % Q(125.),
         "H1       0         1         1         0",
         "H2    %.3f    0.013" % L(100.)]
    for d in (0.0, 8.0, 8.5, 9.0, 9.5, 10.0):
        s.append("H3    %.4f   %.3f    0            0          %.5f" % (L(d), A(1000.), Q(5.)))
    s += ["H4   %.4f        %.4f       1.5" % (c1, L(8.)), "H7      0    0.    0.", "H8   %.3f       25.    0.0       0.0" % (4000.*CFS if si else 4000.)]
    for t, q in hy:
        s.append("J1   %.1f    %.5f      300." % (t, Q(q)))
    s.append("$ENDPROGRAM")
    return "\n".join(s) + "\n"
open("PS_us.dat", "w").write(deck(False)); open("PS_si.dat", "w").write(deck(True))
