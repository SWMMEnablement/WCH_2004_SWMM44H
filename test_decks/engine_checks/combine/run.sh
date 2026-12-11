#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Group 4 (Combine): Runoff runs A (300 s, from 31 Dec 1989), B (900 s, same start), E/F (6 h later),
# G (900 s, from 1 Jan 1990); combined with ICOMB 1 and 0 in both orders; dates.py reads the stamps.
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py; E=${1:-$SWMM4_HOME/build}/swmm44h.exe
mkdir -p runs; cd runs; cp ../*.dat .
for d in A B C D E F G AB1 AB0 AA1 CD1 AE1 EA1 AF1 FA1 AG1 GA1; do timeout 60 $E $d.dat $d.out </dev/null >/dev/null 2>&1; done
for f in A B E F G AB1 AB0 AE1 EA1 AF1 FA1 AG1 GA1; do python3 ../dates.py $f.INT; done
python3 - <<'PY'
import sys, collections; sys.path.insert(0, "..")
import dates
v = lambda r: sum(x[2]*x[3] for x in r)
A, G, AG, GA = (dates.recs(f + ".INT") for f in ("A", "G", "AG1", "GA1"))
print("A+G %.0f; AG1 %.0f (%.1f%%), of it in records dated 9999999 %.0f; GA1 %.0f (%.1f%%)" % (v(A)+v(G), v(AG), 100*(v(AG)/(v(A)+v(G))-1), v([x for x in AG if x[0] == 9999999]), v(GA), 100*(v(GA)/(v(A)+v(G))-1)))
z = [x for x in GA if x[0] == 1990001 and x[1] == 0.0]
print("GA1: %d records stamped 1990001 00:00 carry %.0f ft3, peak %.2f cfs; A before 1 Jan %.0f ft3, peak %.2f" % (len(z), v(z), max(x[3] for x in z), v([x for x in A if x[0] == 1989365]), max(x[3] for x in A)))
c = collections.Counter((x[0], x[1]) for x in GA); print("GA1 stamps used 3 times:", sum(1 for n in c.values() if n == 3))
PY
