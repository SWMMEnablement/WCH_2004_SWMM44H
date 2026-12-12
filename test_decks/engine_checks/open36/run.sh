#!/bin/sh
# Stage 36: the two items left open. (1) TRANS37 under the finding 45 carry trial: the deck as made,
# then with the conduit slope raised tenfold and a hundredfold so it no longer surcharges, and with a
# carry that is dropped while ROUTE sees the conduit full (fix_carry_free.sed). (2) T2 with Villemonte
# submergence (ISUBEQ 1): manhole area, the weir top (so it never becomes an orifice), against ISOL 2.
# usage: sh run.sh <january5_2003_examples>   (about 1 minute)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build; T2=${T2:-$D/../../made_up/T2.dat}
[ -d "$S" ] || { echo "usage: sh run.sh <january5_2003_examples>"; exit 1; }
G=$E/extran/weir/fix_gate.sed; [ -f $G ] || G=$E/weirpulse/fix_gate.sed
sh $E/pscale/build_multi.sh carry ROUTE.FOR=$E/route45/fix_carry.sed >/dev/null
sh $E/pscale/build_multi.sh carryf ROUTE.FOR=$E/route45/fix_carry_free.sed >/dev/null
cat $G $E/dqdh/fix_dqdh_sub.sed > gds.sed
sh $E/pscale/build_multi.sh ds BOUND.FOR=$E/dqdh/fix_dqdh_sub.sed >/dev/null
sh $E/pscale/build_multi.sh gds BOUND.FOR=$D/gds.sed >/dev/null
W=$D/work; rm -rf "${W:?}"; mkdir -p $W
tr -d '\032\r' < $(ls $S/* | grep -i '/TRANS37\.dat$') > $W/t37.dat
echo "== TRANS37 (one 1000-ft power-function channel, QFULL 18.8 cfs, inflow 1 -> 100 -> 1 cfs): flow continuity / final surcharge storage ft3 / outflow ft3"
for sl in 0.01 0.1 1.0; do sed "s/^E1  2000  1000   0      0      15  1000. 9.0  0.01 /E1  2000  1000   0      0      15  1000. 9.0  $sl /" $W/t37.dat > $W/u.dat
  line="slope $sl:"; for b in build build_carry build_carryf; do (cd $W && rm -f o.out && $SWMM4_HOME/$b/swmm44h.exe u.dat o.out </dev/null >/dev/null 2>&1; tr -d '\000\014' < o.out > o.txt)
    line="$line $b $(grep -a 'Percent flow continuity error' $W/o.txt | sed 's/.*error\.*//' | awk '{print $1}')% / $(grep -a 'FINAL SURCHARGE STORAGE' $W/o.txt | awk '{print $(NF-4)}') / $(grep -a 'Sum of TRANSPORT Outflows' $W/o.txt | awk '{print $(NF-4)}') |"; done; echo "$line"; done
run() { (cd $W && rm -f t.out && $1/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
  tr -d '\000\014' < t.out > t.txt; echo "$(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')% / $(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}') ft"); }
echo "== T2 as made (continuity / junction 30 max): stock | fix_dqdh_sub | gate patch + fix_dqdh_sub"
for v in "12.57 10.0 0" "12.57 10.0 1" "100 10.0 1" "500 10.0 1" "2000 10.0 1" "12.57 20.0 0" "12.57 20.0 1"; do set -- $v
  for isol in 0 2; do sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  $2  8.0  3.33  $3 /; s/^B2     0     0     12.57/B2     0     0     $1/; s/^B0  0 /B0  $isol /" $T2 > $W/x.dat
    echo "AMEN $1, weir top $2 ft, ISUBEQ $3, ISOL $isol: $(run $B) | $(run ${B}_ds) | $(run ${B}_gds)"; done; done
echo "== weirs by submergence option in the 2003 Extran decks (field 9 of G1; blank means 0)"
for f in $(grep -l -a '^\$EXTRAN' $S/*.DAT $S/*.dat 2>/dev/null); do grep -a -E '^G1[ ,]' $f | awk '{print ($9 == "1" ? "ISUBEQ 1" : "ISUBEQ 0 or blank")}'; done | sort | uniq -c
rm -rf "${W:?}" gds.sed
