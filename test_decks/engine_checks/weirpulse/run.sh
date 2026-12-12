#!/bin/sh
# Deck T2 (relief weir with a flap gate) on finding 15's gate patch: every BOUND call for the weir is
# logged (time, IT, Y1, Y2, crest, head, direction, flow) at 10, 5, 2 and 1 s steps; then the same
# with the weir's dQ/dH added to the surcharge iteration (fix_dqdh.sed, an attempt that does not help).
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); tr -d '\r' < $D/../../made_up/T2.dat > T2_src.dat; cp T2_src.dat T2.dat
cat $D/fix_gate.sed log.sed > gate_log.sed; cat gate_log.sed fix_dqdh.sed > gate_log_dq.sed
sh $E/pscale/build_multi.sh gatelog BOUND.FOR=$D/gate_log.sed >/dev/null; sh $E/pscale/build_multi.sh gatedq BOUND.FOR=$D/gate_log_dq.sed >/dev/null
for dt in 10 5 2 1; do n=$((43200/dt)); sed "s/^B1   4320  10.0   0.0   1    4320/B1   $n  $dt.0   0.0   1    $n/" T2.dat > t$dt.dat
  for b in gatelog gatedq; do rm -f fort.86; $SWMM4_HOME/build_$b/swmm44h.exe t$dt.dat t.out >/dev/null 2>&1
    echo "dt $dt s, $b: continuity $(tr -d '\000\014' < t.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%, max weir flow $(awk 'BEGIN{m=0}{if($8>m)m=$8}END{print m}' fort.86) cfs, calls over 150 cfs $(awk '$8>150' fort.86 | wc -l), junction 30 max $(tr -d '\000\014' < t.out | grep -a -E '^ +30 +115.00' | tail -1 | awk '{print $6}') ft"; done
  [ $dt = 1 ] && { rm -f fort.86; $SWMM4_HOME/build_gatelog/swmm44h.exe t1.dat t.out >/dev/null 2>&1; echo "dt 1 s, calls from 5204 to 5207 s:"; awk '$1>=5204 && $1<=5207' fort.86; }; done
rm -f t.out fort.86 t*.dat T2.dat T2_src.dat gate_log*.sed
