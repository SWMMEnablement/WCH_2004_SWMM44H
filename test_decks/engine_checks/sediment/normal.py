"""Normal depth over the sediment bed: the true section (a 4-ft circle above a flat bed 2 ft up)
against the section SEDEPTH1 builds (circle tables scaled to the remaining depth, area and
hydraulic radius). Manning, n 0.013, S 0.002."""
import math
r, sed, n, S = 2.0, 2.0, 0.013, 0.002
def circ(y, D):            # area and wetted perimeter of depth y in a circle of diameter D
    R = D / 2; th = 2 * math.acos((R - y) / R); return R * R * (th - math.sin(th)) / 2, R * th
def true(h):               # flow depth h above the bed
    A = circ(sed + h, 2 * r)[0] - circ(sed, 2 * r)[0]
    P = circ(sed + h, 2 * r)[1] - circ(sed, 2 * r)[1] + 2 * math.sqrt(r * r - (r - sed) ** 2)
    return A, P
A0, P0 = circ(2 * r, 2 * r); As, Ps = circ(sed, 2 * r); W = 2 * math.sqrt(r * r - (r - sed) ** 2)
AF = A0 - As; RF = AF / (P0 - Ps + W); DP = 2 * r - sed            # SEDEPTH1's new AFULL, RFULL, DEEP
def coded(h):              # circle shape functions (exact circle in place of ANORM/HRNORM tables)
    a, p = circ(h, DP); a0, p0 = circ(DP, DP); A = AF * a / a0; Rh = RF * (a / p) / (a0 / p0); return A, A / Rh
def q(f, h): A, P = f(h); return 1.486 / n * A * (A / P) ** (2 / 3) * math.sqrt(S)
def solve(f, Q):
    lo, hi = 1e-6, 2.0 - 1e-6
    for _ in range(100):
        m = (lo + hi) / 2; lo, hi = (m, hi) if q(f, m) < Q else (lo, m)
    return lo
print("remaining section: AFULL %.3f ft2 (true %.3f), RFULL %.3f ft" % (AF, true(2.0)[0], RF))
for h in (0.25, 0.5, 1.0, 1.5):
    print("depth %.2f ft above bed: area true %.3f, coded %.3f (%+.0f%%); width true %.2f" % (h, true(h)[0], coded(h)[0], 100 * (coded(h)[0] / true(h)[0] - 1), 2 * math.sqrt(r * r - (r - sed - h) ** 2)))
for Q in (2, 5, 10):
    print("Q %d cfs: normal depth above bed, true section %.2f ft, coded section %.2f ft" % (Q, solve(true, Q), solve(coded, Q)))
