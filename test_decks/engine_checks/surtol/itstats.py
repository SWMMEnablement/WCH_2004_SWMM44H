# per step: iterations used and whether the step ended unconverged (last |ERROR| > TOL)
import sys
last = {}
for l in open(sys.argv[1]):
    t, it, e, tol = l.split(); last[t] = (int(it), abs(float(e)), float(tol))
n = len(last); unc = sum(1 for v in last.values() if v[1] > v[2]); its = sum(v[0] + 1 for v in last.values())
sur = sum(1 for v in last.values() if v[0] > 0 or v[1] > 0)
print(f"steps {n}, steps with surcharge {sur}, ended unconverged {unc}, iterations {its}")
