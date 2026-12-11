"""Small SWMM 4.4H Transport decks (US units, no quality).
deck(elements, inflows, *, ndt, dt, storage=[], extra=[], b3=(1,0,0,0), out=..., prt=...)
  elements: list of (noe, nue1, nue2, nue3, ntype, dist, geom1, slope_pct, rough, geom2, barrel, geom3)
  inflows: (list of manhole numbers, list of (t_hr, [q per manhole]))
  storage: list of G-line blocks (lists of strings), one per type 22 element, in E1 order
"""
def deck(elements, inflows, *, ndt, dt=60.0, storage=(), extra=(), b3=(1, 0, 0, 0), out=None,
         prt=None, title="swmm4-lean Transport check", niter=4, after_h=()):
    js, rows = inflows
    out = out or elements[-1][0]
    prt = prt or [e[0] for e in elements if e[4] >= 19][:4]
    L = ["SW    1      0       9", "MM   7       1         2          3        10         11        12       13",
         "$TRANSPORT", f"A1  '{title}'", "A1  'swmm4-lean engine'",
         "B0       0     0      0      0",
         f"B1  {ndt}   {len(js)}     0     {len(prt)}     1    0      0     {niter}   19940101  0      0",
         f"B2 {dt}  0.0001  0.0    0.0  0.00001   100.0",
         "B3   " + "  ".join(str(x) for x in b3),
         "C1    0      0"]
    for e in elements:
        L.append("E1 " + "  ".join(str(x) for x in e) + "  ' '")
    for g in storage:
        L += list(g)
    L += list(extra)
    L.append(f"H1   {out}")
    L.append("I1   " + "  ".join(str(j) for j in js))
    L.append("J2   " + "  ".join(str(p) for p in prt))
    L += list(after_h)
    for t, qs in rows:
        for q in qs:
            L.append(f"R1  {t}  {q}")
    L.append("$ENDPROGRAM")
    return "\n".join(L) + "\n"
