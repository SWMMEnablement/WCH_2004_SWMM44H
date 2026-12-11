#!/bin/sh
# Finding 56 patch (fix_stamp.sed): write each merged record with the stamp of the file it came
# from, and never with the end-of-file marker. Reruns the Combine decks and the Transport decks of
# down/ on the patched build. Run ./run.sh and down/run.sh first for the stock numbers.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
sh ../build_variant.sh cbstamp $D/fix_stamp.sed COMBIN.FOR >/dev/null; E=$SWMM4_HOME/build_cbstamp/swmm44h.exe
mkdir -p runs_fix; cd runs_fix; cp ../*.dat .
for d in A B C D E F G AB1 AB0 AA1 CD1 AE1 EA1 AF1 FA1 AG1 GA1; do timeout 60 $E $d.dat $d.out </dev/null >/dev/null 2>&1; done
python3 - <<'PY'
import sys; sys.path.insert(0, "..")
import dates
v = lambda r: sum(x[2]*x[3] for x in r)
bad = lambda r: sum(1 for a, b in zip(r, r[1:]) if (b[0], b[1]) <= (a[0], a[1]))
A, G, AG, GA = (dates.recs(f + ".INT") for f in ("A", "G", "AG1", "GA1"))
print("patched: A+G %.0f; AG1 %.0f, %d records at 9999999, %d stamps not increasing; GA1 %.0f, %d stamps not increasing" % (v(A)+v(G), v(AG), sum(1 for x in AG if x[0] == 9999999), bad(AG), v(GA), bad(GA)))
PY
cd ../down; mkdir -p fix; cd fix
python3 -c "exec(open('../make_decks.py').read().replace(\"'../runs/\", \"'../../runs_fix/\"))"
for f in AB1 AG1 GA1; do timeout 60 $SWMM4_HOME/build/swmm44h.exe D_$f.dat D_$f.out </dev/null >/dev/null 2>&1
  echo "Transport reading patched $f: $(tr -d '\000\014' < D_$f.out | grep -a 'Sum of WET WEATHER Inflow' | tr -s ' ' | cut -d' ' -f2-9)"; done
