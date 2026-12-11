"""PSI = Q/QFULL against A/AFULL from the geometry itself, for every logged PSI call."""
import math, sys
def rect(D, b):
    def g(y): return b*y, b + 2*y
    return g, D, (b*D, 2*(b + D))
def basket(h, b):
    r = b/2
    def g(y):
        if y <= h: return b*y, b + 2*y
        z = min(y - h, r); return b*h + z*math.sqrt(r*r - z*z) + r*r*math.asin(z/r), b + 2*h + 2*r*math.asin(z/r)
    return g, h + r, (b*h + math.pi*r*r/2, b + 2*h + math.pi*r)
def tribot(D, b, h3):
    k = math.sqrt(h3*h3 + b*b/4)
    def g(y):
        if y <= h3: return y*y*b/(2*h3), 2*y*k/h3
        return b*h3/2 + b*(y - h3), 2*k + 2*(y - h3)
    return g, D, (b*(D - h3/2), 2*k + 2*(D - h3) + b)
def roundbot(d1, b, r):
    th = 2*math.asin(b/(2*r)); ha = r*(1 - math.cos(th/2)); seg = r*r/2*(th - math.sin(th))
    def g(y):
        if y <= ha:
            c = math.acos((r - y)/r); return r*r*c - (r - y)*math.sqrt(max(2*r*y - y*y, 0)), 2*r*c
        return seg + b*(y - ha), r*th + 2*(y - ha)
    return g, ha + d1, (seg + b*d1, r*th + 2*d1 + b)
def trap(D, b, s):
    def g(y): return y*(b + y/s), b + 2*y*math.sqrt(1 + 1/(s*s))
    return g, D, g(D)
SH = {2: rect(3, 4), 10: basket(2, 4), 11: tribot(4, 4, 1), 12: roundbot(3, 4, 3), 13: trap(3, 4, 0.5)}
def psi_true(t, a):
    g, ymax, (Af, Pf) = SH[t]; A = a*Af
    lo, hi = 0.0, ymax*(1 if a <= 1 else 3)
    for _ in range(200):
        m = (lo + hi)/2; lo, hi = (m, hi) if g(m)[0] < A else (lo, m)
    Aa, P = g(lo)
    return (A*(A/P)**(2/3))/(Af*(Af/Pf)**(2/3))
for t in SH:
    rows = [tuple(map(float, l.split())) for l in open(f"T{t}.psi")]
    rows = [(a, p) for (_, a, p) in rows if 0 < a <= 1.0]
    worst = max(rows, key=lambda r: abs(r[1] - psi_true(t, r[0])))
    errs = sorted(abs(p - psi_true(t, a)) for a, p in rows)
    print(f"type {t:2d}: {len(rows)} calls, alpha {min(a for a,_ in rows):.4f}-{max(a for a,_ in rows):.4f}; "
          f"max |PSI - true| {errs[-1]:.5f} at alpha {worst[0]:.4f} (engine {worst[1]:.5f}, geometry {psi_true(t, worst[0]):.5f}); median {errs[len(errs)//2]:.6f}")
