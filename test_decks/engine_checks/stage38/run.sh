#!/bin/sh
# Stage 38, Villemonte (ISUBEQ 1) on deck T2. Two ideas from SWMM5 and from BOUND's own default table.
# relax_it.sed / relax_all.sed: under-relax the weir flow by half, between iterations (as SWMM5
# dynwave.c findNonConduitFlow does with Omega = 0.5) or at every call. vil_tail.sed.in with
# dqdh_vtail.sed.in: above a depth ratio RVIL, replace Villemonte's factor by a straight line to zero
# at a ratio of 1 (the default table already ends that way, 0.4 to 0 over 0.95-1), with the matching
# slope in the surcharge denominator. All on top of stage 37's fix_dqdh_vil.sed.
# usage: sh run.sh   (about 2 minutes)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build; T2=${T2:-$D/../../made_up/T2.dat}
G=$E/extran/weir/fix_gate.sed; [ -f $G ] || G=$E/weirpulse/fix_gate.sed; V=$E/stage37/fix_dqdh_vil.sed
W=$D/work; rm -rf "${W:?}"; mkdir -p $W
cat $G $V > $W/gv.sed
sh $E/pscale/build_multi.sh dv BOUND.FOR=$V >/dev/null
sh $E/pscale/build_multi.sh gdv BOUND.FOR=$W/gv.sed >/dev/null
for v in it all; do sh $E/pscale/build_multi.sh vr$v BOUND.FOR=$V BOUND.FOR=$D/relax_$v.sed >/dev/null
  sh $E/pscale/build_multi.sh gvr$v BOUND.FOR=$W/gv.sed BOUND.FOR=$D/relax_$v.sed >/dev/null; done
for r in 0.9 0.95 0.98; do sed "s/RVIL/$r/g" vil_tail.sed.in > $W/vt$r.sed; sed "s/RVIL/$r/g" dqdh_vtail.sed.in > $W/dvt$r.sed
  cat $G $W/dvt$r.sed > $W/gdvt$r.sed
  sh $E/pscale/build_multi.sh vt$r BOUND.FOR=$W/dvt$r.sed BOUND.FOR=$W/vt$r.sed >/dev/null
  sh $E/pscale/build_multi.sh gvt$r BOUND.FOR=$W/gdvt$r.sed BOUND.FOR=$W/vt$r.sed >/dev/null; done
sh $E/pscale/build_multi.sh lgvt BOUND.FOR=$W/gdvt0.95.sed BOUND.FOR=$W/vt0.95.sed TRANSX.FOR=$E/weir74/ledger.sed >/dev/null
run() { (cd $W && rm -f t.out && $SWMM4_HOME/build_$1/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
  tr -d '\000\014' < t.out > t.txt; echo "$(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')/$(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}')"); }
echo "== T2 as made, continuity % / junction 30 max ft. Without the gate patch: stage 37 | relax between iterations | relax always | tail at 0.90 | 0.95 | 0.98"
echo "   with finding 15's gate patch: the same six, prefixed g"
for sub in 1 0; do for dt in 10 1; do n=$((43200/dt)); for isol in 0 1 2; do
  sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  $sub /; s/^B1   4320  10.0   0.0   1    4320/B1   $n  $dt.0   0.0   1    $n/; s/^B0  0 /B0  $isol /" $T2 > $W/x.dat
  echo "ISUBEQ $sub, $dt s, ISOL $isol: $(run dv) $(run vrit) $(run vrall) $(run vt0.9) $(run vt0.95) $(run vt0.98) | g: $(run gdv) $(run gvrit) $(run gvrall) $(run gvt0.9) $(run gvt0.95) $(run gvt0.98)"; done; done; done
echo "== ISUBEQ 1, 1 s, ISOL 1, gate patch + tail at 0.95: chamber depth (ft)"
sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  1 /; s/^B1   4320  10.0   0.0   1    4320/B1   43200  1.0   0.0   1    43200/; s/^B0  0 /B0  1 /" $T2 > $W/x.dat
(cd $W && rm -f fort.85 && $SWMM4_HOME/build_lgvt/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
 awk '$5>9 {n++} {if($5>m){m=$5;t=$1}} END{printf "steps above 9 ft: %d; peak %.2f ft at %d s\n", n, m, t}' fort.85
 t0=$(awk '{if($5>m){m=$5;t=$1}} END{print t}' fort.85); awk -v t0=$t0 '$1>=t0-4 && $1<=t0+4 {printf "%d:%.2f ", $1, $5} END{print ""}' fort.85)
rm -rf "${W:?}"
