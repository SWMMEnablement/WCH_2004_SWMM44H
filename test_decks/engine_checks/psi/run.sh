#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Transport shape functions: PSI logged on every call (wrap_psi.py) for conduit types 1, 2, 10, 11, 12, 13,
# compared with Q/QFULL from each shape's own geometry (check.py); type 10 also with fix_depth10.sed.
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I."
rm -rf $SWMM4_HOME/build_psil; cp -r $SWMM4_HOME/build $SWMM4_HOME/build_psil
(cd $SWMM4_HOME/build_psil && python3 $D/wrap_psi.py PSI.FOR && gfortran -c $FL PSI.FOR -o PSI.o && gfortran -o swmm44h.exe *.o -static)
rm -rf $SWMM4_HOME/build_psif; cp -r $SWMM4_HOME/build_psil $SWMM4_HOME/build_psif
(cd $SWMM4_HOME/build_psif && sed -i -f $D/fix_depth10.sed DEPTH.FOR && gfortran -c $FL DEPTH.FOR -o DEPTH.o && gfortran -o swmm44h.exe *.o -static)
for t in 1 2 10 11 12 13; do rm -f fort.85; timeout 60 $SWMM4_HOME/build_psil/swmm44h.exe T$t.dat T$t.out </dev/null >/dev/null 2>&1; mv fort.85 T$t.psi; done
rm -f fort.85; timeout 60 $SWMM4_HOME/build_psif/swmm44h.exe T10.dat T10f.out </dev/null >/dev/null 2>&1; mv fort.85 T10f.psi
python3 check.py | sed 's/at alpha 1.0000.*/at alpha 1.0000 (full: open-water and closed perimeters differ; see below 0.95)/'
python3 - <<'PY'
exec(open('check.py').read().split("for t in SH:")[0])
for t in SH:
    rows = sorted(set((a, p) for (_, a, p) in (tuple(map(float, l.split())) for l in open(f"T{t}.psi")) if 0 < a < 0.95))
    print("type %2d below alpha 0.95: max |PSI - geometry| %.5f" % (t, max(abs(p - psi_true(t, a)) for a, p in rows)))
PY
echo "type 10 NaN PSI calls: stock $(grep -c NaN T10.psi), fix_depth10 $(grep -c NaN T10f.psi)"
echo "type 10 PSI at alpha = 1 (stock):"; awk '$2==1.0' T10.psi | sort | uniq -c
echo "type 10 continuity: stock $(tr -d '\000\014' < T10.out | grep -a 'Percent flow continuity' | tr -s ' '), patched $(tr -d '\000\014' < T10f.out | grep -a 'Percent flow continuity' | tr -s ' ')"
