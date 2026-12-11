"""Small SWMM 4.4H Runoff deck writer for the Lean checks (US units)."""
def runoff(title, rain, *, step=300, days=1.0, infilm=0, isnow=0, h1=None,
           extra_after_e=(), extra_b=(), start=(0, 1, 6, 1989), rdii=None,
           kthis_hours=1.0, prt=(100,)):
    hr, day, mon, yr = start
    L = ["SW    1      0       9",
         "MM   9       1         2          3        10         11        12       13",
         "           14           15",
         "$RUNOFF",
         f"A1  '{title}'", "A1  'Lean check deck'",
         f"B1   0      {isnow}    1     {infilm}      0      0   {hr:02d}   0   {day}    {mon}    {yr}",
         "B2     0       0       1       50      1        1",
         f"B3   {step}.   {step}.   {step}.   3     {days}"]
    L += list(extra_b)
    L.append("D1       0")
    pairs = [(float(i) * kthis_hours, v) for i, v in enumerate(rain)]
    pairs.append((len(rain) * kthis_hours, 0.0))
    L.append(f"E1  1    1     0      0     1     1     {len(pairs)}     {kthis_hours}    0.0")
    L += [f"E3  {t:8.3f}   {v:8.4f}" for t, v in pairs]
    L += list(extra_after_e)
    L += h1
    L += ["M1     1     0", "M2    0          0         0",
          "M3    " + "  ".join(str(p) for p in prt), "$ENDPROGRAM"]
    return "\n".join(L) + "\n"

def h1_line(name=100, inlet=100, width=500.0, area=10.0, pimp=0.0, slope=0.01,
            nimp=0.015, nperv=0.25, sto1=0.05, sto2=0.2, p1=3.0, p2=0.5, p3=0.0011,
            rmaxinf=0.0):
    return (f"H1  1   {name}    {inlet}    {width}   {area}    {pimp} {slope}   {nimp}"
            f"    {nperv}      {sto1}   {sto2}    {p1}   {p2}  {p3}    {rmaxinf}")
