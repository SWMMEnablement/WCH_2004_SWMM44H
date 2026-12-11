#!/bin/sh
# Stage 34: the rest of the surcharge denominator. XROUTE/YROUTE move a surcharged junction by
# CORR*SUMQS/SUMAL; SUMAL should hold dQ/dH of every outlet. Stage 33 added a free weir's 1.5 Q/H
# (finding 74). Here: (1) fix_dqdh_sub.sed, the same plus the slope of the default submergence
# table (ISUBEQ 0) for a drowned weir; (2) fix_pump3.sed, the slope of an IPTYP 3 pump curve
# (finding 77). Both in BOUND, ISOL 0 and 1 only. The ISOL 2 runs are the reference: ZROUTE has
# no surcharge iteration.
# usage: sh run.sh [folder of 2003 decks]   (about 2 minutes on 2 cores with the folder)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); T=${T2:-$D/../../made_up/T2.dat}; M=$(dirname $T)
python3 - $T <<'PY'
import sys
s = open(sys.argv[1]).read().replace("\r", "").split("\n"); out = []
for l in s:
    if l.startswith("K3 "):
        t = l.split(); t[3] = "1.0"; l = "K3  " + "  ".join(t[1:])
    out.append(l.replace("G1  30  41  2 ", "G1  30  41  1 "))
open("low.dat", "w").write("\n".join(out))
PY
B=$SWMM4_HOME/build; G=$E/extran/weir/fix_gate.sed; [ -f $G ] || G=$E/weirpulse/fix_gate.sed
cat $G fix_dqdh_sub.sed > gds.sed; cat $G $E/weir74b/fix_dqdh.sed > gd.sed
sh $E/pscale/build_multi.sh d33 BOUND.FOR=$E/weir74b/fix_dqdh.sed >/dev/null
sh $E/pscale/build_multi.sh ds BOUND.FOR=$D/fix_dqdh_sub.sed >/dev/null
sh $E/pscale/build_multi.sh gate74 BOUND.FOR=$G >/dev/null
sh $E/pscale/build_multi.sh gd BOUND.FOR=$D/gd.sed >/dev/null
sh $E/pscale/build_multi.sh gds BOUND.FOR=$D/gds.sed >/dev/null
sh $E/pscale/build_multi.sh p3 BOUND.FOR=$D/fix_pump3.sed >/dev/null
sh $E/pscale/build_multi.sh p34 BOUND.FOR=$D/fix_dqdh_sub.sed BOUND.FOR=$D/fix_pump3.sed >/dev/null
sh $E/pscale/build_multi.sh ledger TRANSX.FOR=$E/weir74/ledger.sed >/dev/null
sh $E/pscale/build_multi.sh ledgerp3 TRANSX.FOR=$E/weir74/ledger.sed BOUND.FOR=$D/fix_pump3.sed >/dev/null
run() { rm -f t.out; $1/swmm44h.exe $2 t.out </dev/null >/dev/null 2>&1; tr -d '\000\014' < t.out > t.txt
  echo "$(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')% / $(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}') ft"; }
echo "== T2 as made (flap gate, creek flood; continuity / junction 30 max): stock | stage 33 fix | with submergence slope | gate patch (finding 15) | gate + stage 33 | gate + submergence slope"
for sub in 0 1; do for dt in 10 1; do n=$((43200/dt)); for isol in 0 1 2; do
  sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  $sub /; s/^B1   4320  10.0   0.0   1    4320/B1   $n  $dt.0   0.0   1    $n/; s/^B0  0 /B0  $isol /" $T > x.dat
  echo "ISUBEQ $sub, $dt s, ISOL $isol: $(run $B x.dat) | $(run ${B}_d33 x.dat) | $(run ${B}_ds x.dat) | $(run ${B}_gate74 x.dat) | $(run ${B}_gd x.dat) | $(run ${B}_gds x.dat)"; done; done; done
echo "== low creek, free weir (stage 33 cases): stock | with submergence slope"
for k in 1 3 5; do for cr in 1.5 2.0 2.5; do sed "s/^G1  30  41  1  2.0 /G1  30  41  $k  $cr /" low.dat > x.dat
  [ $k = 5 ] && sed -i "s/^G1  30  41  5  $cr  10.0  8.0  3.33  0  0  0.0  0.0/G1  30  41  5  $cr  10.0  8.0  2.50  0  0  90.0  0.0/" x.dat
  echo "KWEIR $k, crest $cr ft: $(run $B x.dat) | $(run ${B}_ds x.dat)"; done; done
echo "== IPTYP 3 pump from junction 30 to 41 in place of the weir, low creek: stock | fix_pump3 (ISOL 0, 1); ISOL 2 stock"
for h in "-2.0  -3.0  -4.0" "-2.5  -3.0  -3.5" "-2.8  -3.0  -3.2" "-3.5  -4.0  -4.5"; do
  for isol in 0 1; do sed "s/^G1 .*/H1 3  30 41  0.0  15.0  30.0  $h  0.0  0.0  0.0/; s/^B0  0 /B0  $isol /" low.dat > x.dat
    echo "0, 15, 30 cfs at head differences $h ft, ISOL $isol: $(run $B x.dat) | $(run ${B}_p3 x.dat)"; done
  sed "s/^G1 .*/H1 3  30 41  0.0  15.0  30.0  $h  0.0  0.0  0.0/; s/^B0  0 /B0  2 /" low.dat > x.dat
  echo "0, 15, 30 cfs at head differences $h ft, ISOL 2: $(run $B x.dat)"; done
sed "s/^G1 .*/H1 3  30 41  0.0  15.0  30.0  -2.5  -3.0  -3.5  0.0  0.0  0.0/; s/^B0  0 /B0  1 /" low.dat > x.dat
for b in ledger ledgerp3; do rm -f fort.85; $SWMM4_HOME/build_$b/swmm44h.exe x.dat t.out </dev/null >/dev/null 2>&1
  echo "-- ledger, heads -2.5/-3.0/-3.5, ISOL 1, $b"; python3 $E/weir74/ledger.py fort.85; done
echo "== made-up test bank, stock vs both patches (run clock lines ignored)"
for f in $M/T*.dat; do [ -f $f ] || continue; n=$(basename $f .dat)
  for b in $B ${B}_p34; do (cd $(dirname $f) && rm -f q.out && timeout 60 $b/swmm44h.exe $n.dat q.out </dev/null >/dev/null 2>&1
    tr -d '\000\014' < q.out 2>/dev/null | grep -a -v -E 'Time\.\.\.|Date\.\.\.' > $D/$(basename $b).$n.txt; rm -f q.out scrat3.sav); done
  s=$(grep -a 'ERROR IN CONTINUITY, PERCENT' build.$n.txt | tail -1 | awk '{print $(NF-1)}')
  p=$(grep -a 'ERROR IN CONTINUITY, PERCENT' build_p34.$n.txt | tail -1 | awk '{print $(NF-1)}')
  cmp -s build.$n.txt build_p34.$n.txt && echo "$n identical (${s:-no check printed})" || echo "$n changed: $s% -> $p%"; rm -f build.$n.txt build_p34.$n.txt; done
if [ -n "$1" ]; then R=$D/runs; rm -rf "${R:?}"; mkdir -p $R
  grep -l -a '^\$EXTRAN' $1/*.DAT $1/*.dat 2>/dev/null > $R/list.txt
  echo "== $(wc -l < $R/list.txt) Extran decks from $(basename $1), $(for f in $(cat $R/list.txt); do grep -a -q -E '^G1[ ,]' $f && echo x; done | wc -l) with weirs, $(for f in $(cat $R/list.txt); do grep -a -q -E '^H1 +3 ' $f && echo x; done | wc -l) with IPTYP 3 pumps: stock vs both patches"
  cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $B s $R
  cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} ${B}_p34 d $R
  python3 census.py $R s d; rm -rf "${R:?}"; fi
rm -f x.dat t.out t.txt fort.85 low.dat gd.sed gds.sed scrat3.sav
