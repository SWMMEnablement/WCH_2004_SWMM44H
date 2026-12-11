#!/bin/bash
# Transport linked DO (NWQ = 1), from the shipped test deck TransWQ/TRANSWQtestDOC.TXT.
# usage: bash engine/transwq/run.sh <WCH_2004 folder>   (SWMM4_HOME holds build/)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; W=${1:?give the WCH_2004 folder}
D=$(cd $(dirname $0); pwd); cd $D; B=$SWMM4_HOME/build
tr -d '\r' < $W/TransWQ/TRANSWQtestDOC.TXT > TRANSWQ.dat; python3 make_decks.py TRANSWQ.dat >/dev/null
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I$B"
echo "== QUALPARM harness (rectangle; expected settling depth = A/width): call, DBARSETL, ASSETL, DBAR, WAVG"
gfortran $FL drv_qualparm.f $B/QUALPARM.FOR $B/RADH.FOR $B/DEPTH.FOR $B/VEL.FOR $B/TRBLK.FOR $B/CIRCLE.FOR $B/TINTRP.FOR -o drvqp
echo "1 ft deep, 4 ft wide:"; echo "1.0 4.0" | ./drvqp; echo "2 ft deep, 10 ft wide:"; echo "2.0 10.0" | ./drvqp
sh ../build_variant.sh qp $D/fix_qualparm.sed QUALPARM.FOR >/dev/null
cat fix_f6.sed fix_wind.sed > fix_both.sed
sh ../build_variant.sh f6 $D/fix_f6.sed INTRQUAL.FOR >/dev/null; sh ../build_variant.sh f6w $D/fix_both.sed INTRQUAL.FOR >/dev/null
s() { t=$(tr -d '\000\014' < $1); echo "CBOD settled $(echo "$t" | grep -a -A20 'CBOD       Quality Continuity' | grep -a 'settling' | tr -s ' ' | cut -d' ' -f7), NBOD settled $(echo "$t" | grep -a -A20 'NBOD       Quality Continuity' | grep -a 'settling' | tr -s ' ' | cut -d' ' -f7), reaeration $(echo "$t" | grep -a 'Sum of reaeration' | tr -s ' ' | cut -d' ' -f5)$(echo "$t" | grep -a -m1 'Run ended' | sed 's/^/; /')"; }
for b in build build_qp; do timeout 120 $SWMM4_HOME/$b/swmm44h.exe WQ_base.dat o.out </dev/null >/dev/null 2>&1; echo "WQ_base $b: $(s o.out)"; done
for b in build build_f6 build_f6w; do for d in WQ_F6 WQ_F4; do timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out </dev/null > e.txt 2>&1
  echo "$d $b: $(s o.out)$(grep -a -m1 'Fortran runtime error' e.txt | sed 's/^/; /')"; done; done
gfortran $FL drv_k2.f $B/REAERATE.FOR -o drvk2
echo "== REAERATE, 10 ft deep, 0.05 ft/s, 20 C: wind ft/s, K2 flow, K2 wind, K2 used (1/day)"; for w in 4.572 15.0; do echo $w | ./drvk2; done
rm -f o.out e.txt drvqp drvk2
