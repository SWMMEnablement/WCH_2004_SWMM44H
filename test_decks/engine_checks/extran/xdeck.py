"""Small SWMM 4.4H Extran decks (US units) for the Lean XROUTE checks.

deck(conduits, junctions, outfalls, inflow, ...) -> text
  conduits: list of (name, up, dn, diam_ft, length_ft, n, entk, exitk, otherk)
  junctions: list of (name, ground, invert, qinst, y0)
  outfalls: list of junction names on I1 lines (free outfall, BC 1)
  inflow: (junction, [(t_hr, cfs), ...])
"""
def deck(conduits, junctions, outfalls, inflow, *, ntcyc=1440, delt=10.0, isol=0,
         ksuper=0, nequal=0, amen=12.57, itmax=30, surtol=0.05, title="Lean XROUTE check",
         prt_j=None, prt_c=None, extra_after_d=(), inflows=None):
    pj = prt_j or junctions[0][0]
    pc = prt_c or conduits[0][0]
    L = ["SW    1      0       8",
         "MM   4       1          2          3          4",
         "@              3                        'scrat3.sav'",
         "$EXTRAN",
         f"A1 '{title}'", "A1 'swmm4-lean engine/extran'",
         f"B0  {isol}      {ksuper}",
         f"B1   {ntcyc}  {delt}   0.0   1    {ntcyc}    1    0   19940101",
         f"B2     0     {nequal}     {amen}   {itmax}    {surtol}",
         f"B3   1    1    0    0    {len(inflows[0]) if inflows else 1}",
         f"B4 {pj}", f"B5 {pc}",
         "BB     0       0    0"]
    for (nm, up, dn, d, ln, n, ek, xk, ok) in conduits:
        s = f"C1 {nm} {up} {dn}  0.   1    0.0   {d}  0.0   {ln}  0.0 0.0  {n}  0.0   0.0"
        if nequal >= 2:
            s += f"  {ek} {xk} {ok}"
        L.append(s)
    for (nm, g, z, q, y0) in junctions:
        L.append(f"D1 {nm}   {g}  {z}  {q}  {y0}")
    L += list(extra_after_d)
    for o in outfalls:
        L.append(f"I1   {o}   1")
    L.append("J1   1")
    if inflows is None:
        j, series = inflow
        L += ["K1  1", f"K2  {j}"]
        for t, q in series:
            L.append(f"K3  {t}  {q}")
    else:   # inflows: (list of junctions, list of (t, [q per junction]))
        js, rows = inflows
        L += [f"K1  {len(js)}", "K2  " + "  ".join(str(j) for j in js)]
        for t, qs in rows:
            L.append(f"K3  {t}  " + "  ".join(str(q) for q in qs))
    L.append("$ENDPROGRAM")
    return "\n".join(L) + "\n"

def chain():
    J = [(1, 110.0, 100.0, 0.0, 0.0), (2, 109.0, 99.0, 0.0, 0.0),
         (3, 108.0, 98.0, 0.0, 0.0), (4, 107.0, 97.0, 0.0, 0.0)]
    C = [(101, 1, 2, 2.0, 400.0, 0.013, 0, 0, 0), (102, 2, 3, 2.0, 400.0, 0.013, 0, 0, 0),
         (103, 3, 4, 2.0, 400.0, 0.013, 0, 0, 0)]
    Q = (1, [(0.0, 0.0), (1.0, 20.0), (2.0, 0.0), (99.0, 0.0)])
    return C, J, [4], Q
