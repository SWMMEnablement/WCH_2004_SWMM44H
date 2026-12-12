#!/bin/sh
# FINDA (flow ratio -> area) and PSI logged on every call for Transport shapes 1-13 (wrap.py), checked
# against the shape tables printed by a small driver (tables.f) for the table shapes 1, 3-9.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I."
rm -rf $SWMM4_HOME/build_fa; cp -r $SWMM4_HOME/build $SWMM4_HOME/build_fa; python3 wrap.py $SWMM4_HOME/build_fa
(cd $SWMM4_HOME/build_fa && gfortran -c $FL PSI.FOR -o PSI.o && gfortran -c $FL FINDA.FOR -o FINDA.o && gfortran -o swmm44h.exe *.o -static)
cp tables.f /tmp/prtab.f; (cd $SWMM4_HOME/build && gfortran $FL /tmp/prtab.f TRBLK.o -o /tmp/prtab); /tmp/prtab > tables.txt
for t in 1 3 4 5 6 7 8 9; do rm -f fort.83 fort.85; timeout 60 $SWMM4_HOME/build_fa/swmm44h.exe T$t.dat T$t.out </dev/null >/dev/null 2>&1; mv fort.83 T$t.fa; rm -f fort.85; done
python3 - <<'PY'
import collections
T = collections.defaultdict(list)
for l in open('tables.txt'):
    n, i, a, q = l.split(); T[int(n)].append((float(a), float(q)))
def psi_tab(n, a):
    for (a0, q0), (a1, q1) in zip(T[n], T[n][1:]):
        if a0 <= a <= a1: return q0 + (q1 - q0)*(a - a0)/(a1 - a0)
    return T[n][-1][1]
for n in (1, 3, 4, 5, 6, 7, 8, 9):
    rows = [(ps, al) for (_, ps, al) in (tuple(map(float, l.split())) for l in open(f'T{n}.fa')) if ps > 0]
    mid = [abs(psi_tab(n, al) - ps)/ps for ps, al in rows if 0.015 <= ps <= max(q for _, q in T[n])]
    above = sum(1 for ps, al in rows if ps > max(q for _, q in T[n]))
    print("type %d: %d calls; table curve missed by at most %.6f (relative) for 0.015 <= PS <= table peak; %d calls above the peak (area = full)" % (n, len(rows), max(mid or [0]), above))
PY
