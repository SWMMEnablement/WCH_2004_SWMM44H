#!/bin/sh
# Stage 37. (1) Villemonte submergence with SWMM5's weir derivative: EPA SWMM 5.2.4 link.c computes a
# weir's dq/dh from the free-flow rate before the Villemonte factor (weir_getdqdh is called inside
# weir_getFlow, link.c 2427, and the factor is applied after, 2305-2312). fix_dqdh_vil.sed does the
# same in BOUND for ISUBEQ 1 (1.5 Q/C/H, C the Villemonte factor); for ISUBEQ 0 it is fix_dqdh_sub.sed.
# (2) The finding 45 carry on TRANS37: stood down while the upstream element stores surcharge
# (fix_carry_surge.sed), or clipped so it never pushes the solve into a fallback (fix_carry_clip.sed);
# qlog.sed logs the conduit's inflow, outflow and end areas after each ROUTE call.
# usage: sh run.sh <january5_2003_examples>   (about 3 minutes)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build; T2=${T2:-$D/../../made_up/T2.dat}
[ -d "$S" ] || { echo "usage: sh run.sh <january5_2003_examples>"; exit 1; }
G=$E/extran/weir/fix_gate.sed; [ -f $G ] || G=$E/weirpulse/fix_gate.sed
cat $G $E/dqdh/fix_dqdh_sub.sed > gds.sed; cat $G $D/fix_dqdh_vil.sed > gdv.sed
sh $E/pscale/build_multi.sh ds BOUND.FOR=$E/dqdh/fix_dqdh_sub.sed >/dev/null
sh $E/pscale/build_multi.sh dv BOUND.FOR=$D/fix_dqdh_vil.sed >/dev/null
sh $E/pscale/build_multi.sh gds BOUND.FOR=$D/gds.sed >/dev/null
sh $E/pscale/build_multi.sh gdv BOUND.FOR=$D/gdv.sed >/dev/null
sh $E/pscale/build_multi.sh ldv TRANSX.FOR=$E/weir74/ledger.sed BOUND.FOR=$D/fix_dqdh_vil.sed >/dev/null
sh $E/pscale/build_multi.sh carry ROUTE.FOR=$E/route45/fix_carry.sed >/dev/null
sh $E/pscale/build_multi.sh carrys ROUTE.FOR=$D/fix_carry_surge.sed >/dev/null
sh $E/pscale/build_multi.sh carryc ROUTE.FOR=$D/fix_carry_clip.sed >/dev/null
sh $E/pscale/build_multi.sh qs TRANS.FOR=$D/qlog.sed >/dev/null
sh $E/pscale/build_multi.sh qc TRANS.FOR=$D/qlog.sed ROUTE.FOR=$E/route45/fix_carry.sed >/dev/null
W=$D/work; rm -rf "${W:?}"; mkdir -p $W
run() { (cd $W && rm -f t.out && $1/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
  tr -d '\000\014' < t.out > t.txt; echo "$(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')% / $(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}') ft"); }
echo "== T2 as made (continuity / junction 30 max): stock | fix_dqdh_sub | fix_dqdh_vil | gate + fix_dqdh_sub | gate + fix_dqdh_vil"
for sub in 1 0; do for dt in 10 1; do n=$((43200/dt)); for isol in 0 1 2; do
  sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  $sub /; s/^B1   4320  10.0   0.0   1    4320/B1   $n  $dt.0   0.0   1    $n/; s/^B0  0 /B0  $isol /" $T2 > $W/x.dat
  echo "ISUBEQ $sub, $dt s, ISOL $isol: $(run $B) | $(run ${B}_ds) | $(run ${B}_dv) | $(run ${B}_gds) | $(run ${B}_gdv)"; done; done; done
echo "== ISUBEQ 1, 1 s, ISOL 0, fix_dqdh_vil: chamber depth (ft) second by second around its peak"
sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  1 /; s/^B1   4320  10.0   0.0   1    4320/B1   43200  1.0   0.0   1    43200/" $T2 > $W/x.dat
(cd $W && rm -f fort.85 && $SWMM4_HOME/build_ldv/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
  awk '{if($5>m){m=$5;t=$1}} END{printf "peak %.2f ft at %d s\n", m, t}' fort.85
  awk '$1>=14424 && $1<=14440 {printf "%d:%.2f ", $1, $5} END {print ""}' fort.85)
tr -d '\032\r' < $(ls $S/* | grep -i '/TRANS37\.dat$') > $W/t37.dat
echo "== TRANS37, flow continuity: stock | carry (stage 32) | carry stood down under upstream surcharge | carry clipped"
for q0 in 1.0 5.0; do for sl in 0.01 0.1 1.0; do
  sed "s/^R1  0.0             1.0 /R1  0.0             $q0 /; s/^R1  2.0             1.0 /R1  2.0             $q0 /; s/^R1  3.0             1.0 /R1  3.0             $q0 /; s/^E1  2000  1000   0      0      15  1000. 9.0  0.01 /E1  2000  1000   0      0      15  1000. 9.0  $sl /" $W/t37.dat > $W/u.dat
  line="base flow $q0 cfs, slope $sl:"; for b in build build_carry build_carrys build_carryc; do
    (cd $W && rm -f o.out && $SWMM4_HOME/$b/swmm44h.exe u.dat o.out </dev/null >/dev/null 2>&1; tr -d '\000\014' < o.out > o.txt)
    line="$line $(grep -a 'Percent flow continuity error' $W/o.txt | sed 's/.*error\.*//' | awk '{print $1}')% |"; done; echo "$line"; done; done
echo "== TRANS37 as made: water in minus out against the conduit's booked storage (A1 + A2)/2 x 1000 ft, ft3"
for b in qs qc; do (cd $W && rm -f fort.89 && $SWMM4_HOME/build_$b/swmm44h.exe t37.dat o.out </dev/null >/dev/null 2>&1
  awk '{last[$1]=$0} END{for(t in last) print last[t]}' fort.89 | sort -n > $b.txt)
  echo "-- $([ $b = qs ] && echo stock || echo carry)"
  awk '{vin+=$2*60; vout+=$3*60; if($1%600==0 && $1<=4200) printf "%5d s: in-out %7.0f, booked %7.0f, outflow %6.2f cfs, A2 %6.2f ft2\n",$1,vin-vout,($4+$5)/2*1000,$3,$5}' $W/$b.txt; done
rm -rf "${W:?}" gds.sed gdv.sed
