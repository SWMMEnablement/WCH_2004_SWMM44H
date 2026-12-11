"""The shipped linked-DO test deck (TransWQ/TRANSWQtestDOC.TXT) as given (KWQPAR 0: defaults on F3),
and with KWQPAR 1 and one per-element line for each of the 16 channels repeating the same defaults
(CBOD decay 5.0, NBOD 1.1 /day, air and water 68 F, wind 15 ft/s, SOD 0): labeled F6 as the guide
says, and labeled F4 as INTRQUAL reads them."""
import re, sys
src = sys.argv[1] if len(sys.argv) > 1 else "TRANSWQ.dat"
s = open(src).read().replace("\r", "")
open("WQ_base.dat", "w").write(s)
chan = re.findall(r"^E1 (\d+) .* 13 ", s, re.M)
s1 = s.replace("F3   0     1.046", "F3   1     1.046")
for lab in ("F6", "F4"):
    lines = "\n".join(f"{lab}  {c}  5.0  1.1  68.  68.  15.  0.0" for c in chan)
    open(f"WQ_{lab}.dat", "w").write(s1.replace("F4  0     0      0\n", "F4  0     0      0\n" + lines + "\n"))
print(len(chan), "channels")
