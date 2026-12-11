#!/bin/sh
# Finding 74, a fix. In XROUTE/YROUTE a surcharged junction's correction is CORR*SUMQS/DENOM, where
# DENOM = SUMAL holds dQ/dH of the conduits only. A weir out of a surcharged junction adds nothing to
# DENOM, so the correction overshoots, the junction is pushed back to its crown every iteration and
# the water it should have released is lost. fix_dqdh.sed adds the weir's own dQ/dH (1.5 Q/H for a
# free weir) to SUMAL at both ends, in BOUND, for ISOL 0 and 1. One file, five lines.
# usage: sh run.sh [folder of 2003 decks]   (about 2 minutes on 2 cores with the folder)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); T=${T2:-$D/../../made_up/T2.dat}; M=$(cd $D/../../made_up; pwd)
python3 - $T <<'PY'
import sys
s = open(sys.argv[1]).read().replace("\r", "").split("\n"); out = []
for l in s:
    if l.startswith("K3 "):
        t = l.split(); t[3] = "1.0"; l = "K3  " + "  ".join(t[1:])
    out.append(l.replace("G1  30  41  2 ", "G1  30  41  1 "))
open("low.dat", "w").write("\n".join(out))
PY
B=$SWMM4_HOME/build
sh $E/pscale/build_multi.sh p74 BOUND.FOR=$D/fix_dqdh.sed >/dev/null
sh $E/pscale/build_multi.sh p74e BOUND.FOR=$D/fix_dqdh_exp.sed >/dev/null
sh $E/pscale/build_multi.sh p74stay XROUTE.FOR=$D/fix_stay.sed YROUTE.FOR=$D/fix_stay.sed BOUND.FOR=$D/fix_dqdh.sed >/dev/null
sh $E/pscale/build_multi.sh ledger TRANSX.FOR=$E/weir74/ledger.sed >/dev/null
sh $E/pscale/build_multi.sh ledger74 TRANSX.FOR=$E/weir74/ledger.sed BOUND.FOR=$D/fix_dqdh.sed >/dev/null
sh $E/pscale/build_multi.sh gate74 BOUND.FOR=$E/weirpulse/fix_gate.sed >/dev/null
sed -n '1,$p' $E/weirpulse/fix_gate.sed $D/fix_dqdh.sed > gd.sed
sh $E/pscale/build_multi.sh gatedq74 BOUND.FOR=$D/gd.sed >/dev/null
run() { rm -f t.out; $1/swmm44h.exe $2 t.out </dev/null >/dev/null 2>&1; tr -d '\000\014' < t.out > t.txt
  echo "$(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')% / $(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}') ft"; }
echo "== ledger, crest 2.0 ft (water neither out nor stored, by junction 30's state)"
for b in ledger ledger74; do rm -f fort.85; $SWMM4_HOME/build_$b/swmm44h.exe low.dat t.out </dev/null >/dev/null 2>&1
  echo "-- $b"; python3 $E/weir74/ledger.py fort.85; done
echo "== continuity / junction 30 max elevation: stock, fix, fix with weir-type exponent, fix with stay"
for k in 1 3 5; do for cr in 1.0 1.5 2.0 2.5; do sed "s/^G1  30  41  1  2.0 /G1  30  41  $k  $cr /" low.dat > x.dat
  [ $k = 5 ] && sed -i "s/^G1  30  41  5  $cr  10.0  8.0  3.33  0  0  0.0  0.0/G1  30  41  5  $cr  10.0  8.0  2.50  0  0  90.0  0.0/" x.dat
  echo "KWEIR $k, crest $cr ft: $(run $B x.dat) | $(run ${B}_p74 x.dat) | $(run ${B}_p74e x.dat) | $(run ${B}_p74stay x.dat)"; done; done
for am in 50 200 1000; do for isol in 0 1; do sed "s/^B2     0     0     12.57/B2     0     0     $am/; s/^B0  0 /B0  $isol /" low.dat > x.dat
  echo "crest 2.0, AMEN $am, ISOL $isol: $(run $B x.dat) | $(run ${B}_p74 x.dat)"; done; done
sed "s/^B1   4320  10.0   0.0   1    4320/B1   43200  1.0   0.0   1    43200/" low.dat > x.dat
echo "crest 2.0, 1 s step: $(run $B x.dat) | $(run ${B}_p74 x.dat)"
echo "== T2 as made (flap gate, creek flood): stock, fix, gate patch (finding 15), gate patch + fix, fix with stay"
for dt in 10 1; do n=$((43200/dt)); sed "s/^B1   4320  10.0   0.0   1    4320/B1   $n  $dt.0   0.0   1    $n/" $T > x.dat
  echo "$dt s: $(run $B x.dat) | $(run ${B}_p74 x.dat) | $(run ${B}_gate74 x.dat) | $(run ${B}_gatedq74 x.dat) | $(run ${B}_p74stay x.dat)"; done
echo "== made-up test bank, stock vs fix (run clock lines ignored)"
for f in T1 T1_ctl T2 T3 T3_11 T4_ft2 T4_ac T5_x T5_z T6; do
  for b in $B ${B}_p74; do (cd $M && rm -f q.out && timeout 60 $b/swmm44h.exe $f.dat q.out </dev/null >/dev/null 2>&1
    tr -d '\000\014' < q.out | grep -a -v -E 'Time\.\.\.|Date\.\.\.' > $D/$(basename $b).$f.txt; rm -f q.out); done
  s=$(grep -a 'ERROR IN CONTINUITY, PERCENT' build.$f.txt | tail -1 | awk '{print $(NF-1)}')
  p=$(grep -a 'ERROR IN CONTINUITY, PERCENT' build_p74.$f.txt | tail -1 | awk '{print $(NF-1)}')
  cmp -s build.$f.txt build_p74.$f.txt && echo "$f identical ($s%)" || echo "$f changed: $s% -> $p%"; rm -f build.$f.txt build_p74.$f.txt; done
if [ -n "$1" ]; then R=$D/runs; rm -rf "${R:?}"; mkdir -p $R
  grep -l -a '^\$EXTRAN' $1/*.DAT $1/*.dat 2>/dev/null > $R/list.txt
  echo "== $(wc -l < $R/list.txt) Extran decks from $(basename $1), $(for f in $(cat $R/list.txt); do grep -a -q -E '^G1[ ,]' $f && echo x; done | wc -l) with weirs"
  cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $B s $R
  cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} ${B}_p74 d $R
  python3 census.py $R s d; rm -rf "${R:?}"; fi
rm -f x.dat t.out t.txt fort.85 low.dat gd.sed scrat3.sav
