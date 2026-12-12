#!/bin/sh
# Finding 71: the last bridge cell loses its last bed point. Two openings with one 2 ft pier at
# station 10 ft, chord 110 ft, bed 102 ft: the 20 ft rectangle of ../BR_pier.dat and a trapezoid
# (bed 4-16 ft, banks to 0 and 20 ft at 114 ft). polydump.sed switches on BRIDGE's own polygon
# printout; fix_lastpt.sed advances the point counter before the last point when the loop ends
# normally. Runs on stock, on finding 50's DEPTHX25 fix alone, and on both fixes.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd)
cat polydump.sed fix_lastpt.sed > dump_fixed.sed
sh $E/build_variant.sh brpoly $D/polydump.sed BRIDGES.FOR >/dev/null; sh $E/build_variant.sh brlp $D/dump_fixed.sed BRIDGES.FOR >/dev/null
sh $E/build_variant.sh brdx $D/fix_depthx25.sed DEPTHX.FOR >/dev/null
B=$SWMM4_HOME/build_brboth; rm -rf "${B:?}"; cp -r $SWMM4_HOME/build_brdx $B; (cd $B && sed -i -f $D/fix_lastpt.sed BRIDGES.FOR &&
  gfortran -c -std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I. BRIDGES.FOR -o BRIDGES.o && gfortran -o swmm44h.exe *.o -static)
for f in BR_pier BR_trap_pier; do
  for b in brpoly brlp; do $SWMM4_HOME/build_$b/swmm44h.exe $f.dat o.out >/dev/null 2>&1
    echo "$f cells, $b: $(tr -d '\000\014' < o.out | grep -a 'CELL NUMBER\|^POINT' | awk '/CELL/{printf " cell %s:", $3} /POINT/{printf " (%s,%s)", $7, $5}')"; done
  for b in build build_brdx build_brboth; do timeout 60 $SWMM4_HOME/$b/swmm44h.exe $f.dat o.out >/dev/null 2>&1; tr -d '\000\014' < o.out > o.txt
    echo "$f $b: full area $(grep -a '   1       101' o.txt | head -1 | awk '{print $5}') ft2 | J1 max $(grep -a -E '^ +1 +125.00' o.txt | tail -1 | awk '{print $6}') ft | continuity $(grep -a 'ERROR IN CONTINUITY, PERCENT' o.txt | awk '{print $(NF-1)}')%"; done; done
for b in build build_brboth; do timeout 60 $SWMM4_HOME/$b/swmm44h.exe BR_doc.dat o.out >/dev/null 2>&1; echo "guide bridge 50009 $b: $(tr -d '\000\014' < o.out | grep -a '   1       101' | head -1 | awk '{print $5}') ft2"; done
rm -f o.out o.txt scrat3.sav
