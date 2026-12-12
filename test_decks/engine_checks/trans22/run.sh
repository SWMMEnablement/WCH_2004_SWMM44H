#!/bin/sh
# Stage 39. TRANS22 (0.01 cfs into 4-5.5 ft sewers) reports -135.9%. boxlog.sed logs each conduit's
# four-point box residual after every ROUTE call (boxsum.py adds the last call of each step).
# fix_newton.sed makes NEWTON take its last step before returning (finding 79). fix_dry.sed lets
# ROUTE's dry-conduit shortcut fire only on an empty conduit (tried, no effect). Also: the 2003 and
# made-up Transport decks, the storage and lift decks with findings 43 and 44's patches, and the
# one-step spike left by stage 38's Villemonte tail.
# usage: sh run.sh <january5_2003_examples>   (about 4 minutes on 2 cores)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build; T2=${T2:-$D/../../made_up/T2.dat}
[ -d "$S" ] || { echo "usage: sh run.sh <january5_2003_examples>"; exit 1; }
UB=$E/upbal/fix_upbal_all.sed; LI=$E/tstor/fix_liftinit.sed; [ -f $LI ] || LI=$E/route45/fix_liftinit.sed
CL=$E/tstor/fix_clip.sed
sh $E/pscale/build_multi.sh uball ROUTE.FOR=$UB >/dev/null
sh $E/pscale/build_multi.sh nwt NEWTON.FOR=$D/fix_newton.sed >/dev/null
sh $E/pscale/build_multi.sh nwtub NEWTON.FOR=$D/fix_newton.sed ROUTE.FOR=$UB >/dev/null
sh $E/pscale/build_multi.sh nud NEWTON.FOR=$D/fix_newton.sed ROUTE.FOR=$D/fix_dry.sed ROUTE.FOR=$UB >/dev/null
sh $E/pscale/build_multi.sh box TRANS.FOR=$D/boxlog.sed >/dev/null
sh $E/pscale/build_multi.sh bnwt NEWTON.FOR=$D/fix_newton.sed TRANS.FOR=$D/boxlog.sed >/dev/null
sh $E/pscale/build_multi.sh bnwtub NEWTON.FOR=$D/fix_newton.sed ROUTE.FOR=$UB TRANS.FOR=$D/boxlog.sed >/dev/null
sh $E/pscale/build_multi.sh nwtubl NEWTON.FOR=$D/fix_newton.sed ROUTE.FOR=$UB TRANS.FOR=$LI >/dev/null
W=$D/work; rm -rf "${W:?}"; mkdir -p $W/runs
tr -d '\032\r' < $(ls $S/* | grep -i '/TRANS22\.dat$') > $W/t22.dat
fc() { tr -d '\000\014' < $1 | grep -a 'Percent flow continuity error' | sed 's/.*error\.*//' | awk '{printf "%s%% ", $1}'; }
echo "== TRANS22 by EPSIL: stock | balance fix (stage 38) | Newton fix | Newton + balance; (outflow ft3)"
for e in 0.0001 0.00001 0.000001; do sed "s/^B2   150.0  0.0001 /B2   150.0  $e /" $W/t22.dat > $W/u.dat; line="EPSIL $e:"
  for b in $B ${B}_uball ${B}_nwt ${B}_nwtub; do (cd $W && rm -f o.out && $b/swmm44h.exe u.dat o.out </dev/null >/dev/null 2>&1)
    line="$line $(fc $W/o.out)($(tr -d '\000\014' < $W/o.out | grep -a 'Sum of TRANSPORT Outflows' | awk '{print $(NF-4)}')) |"; done; echo "$line"; done
echo "== TRANS22, box residual summed per conduit over the run"
for b in box bnwt bnwtub; do (cd $W && rm -f fort.88 o.out && $SWMM4_HOME/build_$b/swmm44h.exe t22.dat o.out </dev/null >/dev/null 2>&1
  echo "-- $b $(fc o.out)"; python3 $D/boxsum.py fort.88); done
(cd $W && awk '$2==1' fort.88 >/dev/null; rm -f fort.88 && $SWMM4_HOME/build_box/swmm44h.exe t22.dat o.out </dev/null >/dev/null 2>&1
 echo "-- stock, conduit 1 at the end: time, box ft3, Q12, Q22, A12, A22"; awk '$2==1' fort.88 | tail -1)
echo "== the 2003 Transport decks"
grep -l -a '^\$TRANSPORT' $S/*.DAT $S/*.dat 2>/dev/null > $W/list.txt
for t in s:$B n:${B}_nwt p:${B}_nwtub u:${B}_uball; do cat $W/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} ${t#*:} ${t%%:*} $W/runs; done 2>/dev/null
echo "-- Newton fix alone"; python3 $E/route45/compare.py $W/runs s n
echo "-- Newton fix + balance fix"; python3 $E/route45/compare.py $W/runs s p
python3 $E/upbal/peaks.py $W/runs 2>/dev/null | sed -n '1,4p'
echo "== made-up Transport decks in engine/: stock against Newton + balance, and against balance alone"
for f in $(cd $E && grep -l -a '^\$TRANSPORT' */*.dat */*/*.dat 2>/dev/null | grep -v -E '/runs|/work'); do
  d=$E/$(dirname $f); b=$(basename $f); r="$f:"
  for x in $B ${B}_nwtub ${B}_uball; do r="$r $( (cd $d && rm -f ub_o.out && yes go 2>/dev/null | timeout 120 $x/swmm44h.exe $b ub_o.out >/dev/null 2>&1
      tr -d '\000\014' < ub_o.out 2>/dev/null | grep -a 'Percent flow continuity' | sed 's/.*error\.*//' | awk '{printf "%s ", $1}'; rm -f ub_o.out scrat3.sav) )|"; done; echo "$r"; done > $W/made.txt 2>/dev/null
python3 - $W/made.txt <<'PY'
import sys, statistics
for k, lab in ((1, "Newton + balance"), (2, "balance alone")):
    rows = []
    for l in open(sys.argv[1]):
        name, rest = l.split(":", 1); parts = rest.split("|")
        a = [float(x) for x in parts[0].split()]; b = [float(x) for x in parts[k].split()]
        if a and len(a) == len(b): rows += [(name, i, x, y) for i, (x, y) in enumerate(zip(a, b))]
    ch = [r for r in rows if abs(r[2] - r[3]) > 0.0005]
    print(f"{lab}: {len(rows)} runs; changed {len(ch)}: closer {sum(abs(r[3]) < abs(r[2]) for r in ch)}, further {sum(abs(r[3]) > abs(r[2]) for r in ch)}; median |error| %.3f -> %.3f" % (statistics.median(abs(r[2]) for r in rows), statistics.median(abs(r[3]) for r in rows)))
    for r in sorted(ch, key=lambda r: abs(r[3]) - abs(r[2]), reverse=True)[:2]: print("   furthest: %s run %d: %.3f -> %.3f" % r)
PY
if [ -f $CL ] && [ -f $E/tstor/P_b0.0_dt300.dat ]; then
  sh $E/pscale/build_multi.sh cliponly TSTORG.FOR=$CL >/dev/null
  sh $E/pscale/build_multi.sh clipall TSTORG.FOR=$CL NEWTON.FOR=$D/fix_newton.sed ROUTE.FOR=$UB >/dev/null
  echo "== storage decks (engine/tstor): stock | Newton + balance | clip patch (finding 43) | clip + Newton + balance"
  (cd $E/tstor && for d in P_b0.0_dt300 P_b0.0_dt60 P_b0.5_dt300 P_b0.5_dt60 A_b0.0_dt60 A_b0.5_dt300 F_dt60 F_dt300; do line="$d:"
    for b in build build_nwtub build_cliponly build_clipall; do yes go 2>/dev/null | timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out >/dev/null 2>&1; line="$line $(fc o.out)|"; done; echo "$line"; done; rm -f o.out)
  echo "== lift decks, Newton + balance + lift patch (finding 44)"
  (cd $E/tstor && for d in L_500 L_2000 L_8000 L_8000_6h; do yes go 2>/dev/null | timeout 120 $SWMM4_HOME/build_nwtubl/swmm44h.exe $d.dat o.out >/dev/null 2>&1; echo "$d: $(fc o.out)"; done; rm -f o.out)
fi
echo "== stage 38's spike (T2, ISUBEQ 1, 1 s, ISOL 1, gate patch + Villemonte tail at 0.95): weir flow and chamber depth"
G=$E/extran/weir/fix_gate.sed; [ -f $G ] || G=$E/weirpulse/fix_gate.sed
sed "s/RVIL/0.95/g" $E/stage38/vil_tail.sed.in > $W/vt.sed; sed "s/RVIL/0.95/g" $E/stage38/dqdh_vtail.sed.in > $W/dvt.sed; cat $G $W/dvt.sed > $W/gdvt.sed
sh $E/pscale/build_multi.sh spk BOUND.FOR=$W/gdvt.sed BOUND.FOR=$W/vt.sed BOUND.FOR=$E/testbank/weirpulse/log.sed TRANSX.FOR=$E/weir74/ledger.sed >/dev/null 2>&1 || \
  sh $E/pscale/build_multi.sh spk BOUND.FOR=$W/gdvt.sed BOUND.FOR=$W/vt.sed BOUND.FOR=$E/weirpulse/log.sed TRANSX.FOR=$E/weir74/ledger.sed >/dev/null
sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  1 /; s/^B1   4320  10.0   0.0   1    4320/B1   43200  1.0   0.0   1    43200/; s/^B0  0 /B0  1 /" $T2 > $W/x.dat
(cd $W && rm -f fort.85 fort.86 && $SWMM4_HOME/build_spk/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
 echo "time, chamber depth now, a step before, iterations (ledger)"; awk '$1>=13240 && $1<=13244 {print $1, $5, $6, $7, $8}' fort.85
 echo "weir, last record of each half step: time, IT, Y1, Y2, crest, head, DIR, QP"; awk '$1>=13242 && $1<=13244' fort.86 | awk '{l[$1]=$0} END{for(t in l) print l[t]}' | sort -n)
rm -rf "${W:?}"
rm -f "$D/table.tsv"
