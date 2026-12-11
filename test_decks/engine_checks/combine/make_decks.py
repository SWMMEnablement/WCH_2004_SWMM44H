"""Group 4 (Combine): two Runoff runs over the 1989-90 New Year, at 300 s and 900 s steps,
written to interface files, then combined (ICOMB 1 and 0) and summarised (ICOMB 5)."""
import sys, os
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from deck import runoff, h1_line
rain = [0.0]*20 + [0.2, 0.5, 0.8, 0.6, 0.4, 0.2] + [0.0]*22      # hourly, from 31 Dec 1989 00:00
def ro(name, step, start=(0, 31, 12, 1989), area=10.0):
    d = runoff(f"Combine test {name}", rain, step=step, days=2.0, start=start,
               h1=[h1_line(name=100, inlet=100, area=area, pimp=50.0)])
    d = d.replace("$RUNOFF", "@     9  '%s.INT'\n$RUNOFF" % name, 1)
    open(f"{name}.dat", "w").write(d)
ro("A", 300); ro("B", 900, area=20.0); ro("C", 300, start=(0, 1, 6, 1989))
ro("D", 900, start=(0, 1, 6, 1989), area=20.0)
def comb(name, f1, f2, icomb):
    s = ["SW  2  8  9  9  0", "MM  1  1", f"@   8  '{f1}.INT'", f"@   1  '{f2}.INT'", f"@   9  '{name}.INT'",
         "$COMBIN", f"A1   {icomb}", f"B1 ' {name}'", "B1 ' made-up Combine test'", "B2     5       0", "C1     0      0",
         "$COMBIN", "A1  5", "$ENDPROGRAM"]
    open(f"{name}.dat", "w").write("\n".join(s) + "\n")
def stat(name, f):
    open(f"{name}.dat", "w").write("\n".join(["SW  1  8  0", "MM  1  1", f"@   8  '{f}.INT'", "$COMBIN", "A1  5", "$ENDPROGRAM"]) + "\n")
comb("AB1", "A", "B", 1); comb("AB0", "A", "B", 0); comb("AA1", "A", "A", 1)
comb("CD1", "C", "D", 1)
for f in "ABCD": stat("S" + f, f)
# second file starts six hours after the first, and the other way round
ro("E", 900, start=(6, 31, 12, 1989), area=20.0); ro("F", 600, start=(6, 31, 12, 1989), area=20.0)
comb("AE1", "A", "E", 1); comb("EA1", "E", "A", 1); comb("AF1", "A", "F", 1); comb("FA1", "F", "A", 1)
for f in "EF": stat("S" + f, f)
# second file starts a day later, so its storm (hours 44 to 50) runs past the end of the first (48 h)
ro("G", 900, start=(0, 1, 1, 1990), area=20.0)
comb("AG1", "A", "G", 1); comb("GA1", "G", "A", 1); stat("SG", "G")
