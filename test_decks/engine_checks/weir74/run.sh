#!/bin/sh
# Finding 74, where the water goes: deck T2 with the creek at 1 cfs and no gate (crest at the 2 ft
# pipe's crown). ledger.sed writes, after every ISOL 0/1 step, the system volume, the cumulative
# inflow and outflow and junction 30's depth and flag; ledger.py sums what is neither out nor
# stored. fix_drop.sed (a trial, not a fix) lets a junction that falls back below its crown during
# the surcharge iterations take the free-surface continuity update instead of being skipped.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); T=${T2:-$D/../../made_up/T2.dat}
python3 - $T <<'PY'
import sys
s = open(sys.argv[1]).read().replace("\r", "").split("\n"); out = []
for l in s:
    if l.startswith("K3 "):
        t = l.split(); t[3] = "1.0"; l = "K3  " + "  ".join(t[1:])
    out.append(l.replace("G1  30  41  2 ", "G1  30  41  1 "))
open("low.dat", "w").write("\n".join(out))
PY
sh $E/pscale/build_multi.sh ledger TRANSX.FOR=$D/ledger.sed >/dev/null
sh $E/pscale/build_multi.sh ledgerdrop TRANSX.FOR=$D/ledger.sed XROUTE.FOR=$D/fix_drop.sed YROUTE.FOR=$D/fix_drop.sed >/dev/null
for b in ledger ledgerdrop; do rm -f fort.85; $SWMM4_HOME/build_$b/swmm44h.exe low.dat t.out >/dev/null 2>&1
  echo "== $b: continuity $(tr -d '\000\014' < t.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%, junction 30 max $(tr -d '\000\014' < t.out | grep -a -E '^ +30 +115.00' | tail -1 | awk '{print $6}') ft"
  python3 ledger.py fort.85; done
for cr in 1.5 2.0 2.5; do sed "s/^G1  30  41  1  2.0 /G1  30  41  1  $cr /" low.dat > x.dat
  echo "crest $cr ft: stock $( $SWMM4_HOME/build_ledger/swmm44h.exe x.dat t.out >/dev/null 2>&1; tr -d '\000\014' < t.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%, trial $( $SWMM4_HOME/build_ledgerdrop/swmm44h.exe x.dat t.out >/dev/null 2>&1; tr -d '\000\014' < t.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%"; done
rm -f x.dat t.out fort.85 low.dat
