#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Finding 56 downstream: Transport (one manhole, 1,000 ft of 6-ft pipe, 72 h at 300 s) reading Combine's
# output AG1, GA1, AB1 (location 5) and the Runoff files A, G, B alone (location 100). Run ../run.sh first.
D=$(cd $(dirname $0); pwd); cd $D; E=${1:-$SWMM4_HOME/build}/swmm44h.exe; python3 make_decks.py
for f in AB1 AG1 GA1 A G B; do timeout 60 $E D_$f.dat D_$f.out </dev/null >/dev/null 2>&1
  echo "$f: $(tr -d '\000\014' < D_$f.out | grep -a 'Sum of WET WEATHER Inflow' | tr -s ' ' | cut -d' ' -f2-9)"; done
python3 - <<'PY'
import sys; sys.path.insert(0, '..'); import dates
for f in ('T_AB1', 'T_AG1', 'T_GA1'):
    r = dates.recs(f + '.int'); print("%s: outflow %.0f ft3, flow in the last step %.2f cfs" % (f, sum(x[2]*x[3] for x in r), r[-1][3]))
PY
