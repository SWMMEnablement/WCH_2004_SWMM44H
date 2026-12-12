"""Group 5: the Rain block's user-defined format (IFORM 3) with the rainfall field last or first.
The input guide (RAIN.doc.txt, B2): F1-F7 are field positions; rainfall must be the first (1) or
last (6 or 7) field."""
obs = [(1990, 5, 1, h, 0, v) for h, v in zip(range(10, 15), (0.1, 0.3, 0.5, 0.2, 0.1))] + \
      [(1990, 5, 2, h, 0, v) for h, v in zip((3, 4), (0.4, 0.6))]
open("LAST.DAT", "w").write("".join("%5d%5d%3d%3d%3d%3d%6.2f\n" % ((1,) + o) for o in obs))
open("FIRST.DAT", "w").write("".join("%6.2f%5d%5d%3d%3d%3d%3d\n" % ((o[5], 1) + o[:5]) for o in obs))
def deck(name, dat, b2):
    s = ["SW    1      8       9", "MM   7       1         2          3        10         11        12       13",
         f"@             8                       '{dat}'", f"@             9                       '{name}.INT'",
         "$RAIN", f"A1  ' user format {name}'", "A1  ' group 5 test'", "B0   1       1      0",
         "B1   3      1    1      0       0     1   1  12  50     0  0.4  1111", b2, "$ENDPROGRAM"]
    open(name + ".dat", "w").write("\n".join(s) + "\n")
deck("U_last", "LAST.DAT", "B2  60.0    0     0   '(I5,I5,4I3,F6.2)'  1.0  1  2  3  4  5  6  7")
deck("U_first_doc", "FIRST.DAT", "B2  60.0    0     0   '(F6.2,I5,I5,4I3)'  1.0  2  3  4  5  6  7  1")
deck("U_first_less1", "FIRST.DAT", "B2  60.0    0     0   '(F6.2,I5,I5,4I3)'  1.0  1  2  3  4  5  6  1")
print("total rain in the data: %.2f in" % sum(o[5] for o in obs))
