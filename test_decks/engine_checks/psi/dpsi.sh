#!/bin/bash
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Transport DPSI (dPSI/dALPHA, used in ROUTE's Newton step) logged on every call (wrap_dpsi.py) for the
# six shape decks, against the slope of the geometry; then fix_dpsi.sed for types 12 and 13.
D=$(cd $(dirname $0); pwd); cd $D; S=${SWMM4_HOME:-/home/claude}; python3 make_decks.py
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I."
for v in dpsl dpsf; do rm -rf $S/build_$v; cp -r $S/build $S/build_$v; done
(cd $S/build_dpsl && python3 $D/wrap_dpsi.py DPSI.FOR && gfortran -c $FL DPSI.FOR -o DPSI.o && gfortran -o swmm44h.exe *.o -static)
(cd $S/build_dpsf && sed -i -f $D/fix_dpsi.sed DPSI.FOR && python3 $D/wrap_dpsi.py DPSI.FOR && gfortran -c $FL DPSI.FOR -o DPSI.o && gfortran -o swmm44h.exe *.o -static)
for t in 2 10 11 12 13; do rm -f fort.84; timeout 60 $S/build_dpsl/swmm44h.exe T$t.dat d$t.out </dev/null >/dev/null 2>&1; mv fort.84 T$t.dpsi; done
for t in 12 13; do rm -f fort.84; timeout 60 $S/build_dpsf/swmm44h.exe T$t.dat d${t}f.out </dev/null >/dev/null 2>&1; mv fort.84 T${t}f.dpsi; done
python3 - <<'PY'
exec(open('check.py').read().split("for t in SH:")[0])
for t, f in ((2,'T2'),(10,'T10'),(11,'T11'),(12,'T12'),(12,'T12f'),(13,'T13'),(13,'T13f')):
    rows = sorted(set((a, p) for (_, a, p) in (tuple(map(float, l.split())) for l in open(f + ".dpsi")) if 0.001 < a < 0.95))
    h = 1e-5; d = lambda a: (psi_true(t, a + h) - psi_true(t, a - h)) / (2*h)
    e = sorted(p/d(a) - 1 for a, p in rows); m = max(e, key=abs)
    print("%-4s type %2d: %4d calls, DPSI / geometry slope - 1: median %+.4f, largest %+.4f" % (f, t, len(rows), e[len(e)//2], m))
PY
for t in 12 13; do echo "T$t output lines that change with fix_dpsi: $(diff <(tr -d '\000\014' < d$t.out | grep -av 'Time\|Date\|Elapsed\|named') <(tr -d '\000\014' < d${t}f.out | grep -av 'Time\|Date\|Elapsed\|named') | grep '^[<>]' | tr -s ' ' | tr '\n' ' ')"; done
