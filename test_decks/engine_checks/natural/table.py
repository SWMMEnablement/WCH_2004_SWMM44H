"""The natural channel's printed dimensionless table against the trapezoid's own geometry."""
import math, re, sys
b, s, D = 4.0, 2.0, 3.0
def g(y): return y*(b + s*y), b + 2*y*math.sqrt(1 + s*s), b + 2*s*y
Af, Pf, Tf = g(D); Rf = Af/Pf
def y_of(A):
    lo, hi = 0, D
    for _ in range(100):
        m = (lo + hi)/2; lo, hi = (m, hi) if g(m)[0] < A else (lo, m)
    return lo
t = open(sys.argv[1], errors='ignore').read(); i = t.find('NORMALIZED BY AREA'); rows = {}
for l in t[i:].splitlines()[1:14]:
    nums = l.split()
    if not nums or not nums[0].isdigit(): continue
    for j in range(0, len(nums), 5):
        rows[int(nums[j])] = tuple(map(float, nums[j+1:j+5]))
worst = [0]*4
for k in range(1, 27):
    a = (k-1)/25; A = a*Af; y = y_of(A); _, P, T = g(y); R = A/P if A > 0 else 0
    tr = (R/Rf, y/D, T/Tf, a*(R/Rf)**(2/3)); e = rows[k]
    for j in range(4): worst[j] = max(worst[j], abs(e[j] - tr[j]))
    if k in (1, 2, 26): print(f"point {k}: table {e}, geometry {tuple(round(x, 4) for x in tr)}")
print("largest differences (hydraulic radius, depth, top width, flow):", [round(w, 4) for w in worst])
