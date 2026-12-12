#!/bin/bash
# The shipped linked-DO deck in US units and converted to SI (make_decks.py): every quality sum,
# the hydraulics and the initial table; then finding 66's wind fix and finding 39's limit fix.
# usage: bash engine/wqsi/run.sh [WCH_2004 folder]
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); export SWMM4_HOME; W=${1:-$D/../../../WCH_2004}
tr -d '\r' < $W/TransWQ/TRANSWQtestDOC.TXT > base.txt; python3 make_decks.py base.txt; rm -f base.txt
cat $E/transwq/fix_f6.sed $E/transwq/fix_wind.sed > fix_wind_f6.sed
sh ../build_variant.sh f6w $D/fix_wind_f6.sed INTRQUAL.FOR >/dev/null
sh ../build_variant.sh qs39 $D/fix_limit.sed QUALSOLN.FOR >/dev/null
row() { tr -d '\000\014' < $1 | awk '/ELEMENT FLOWS, AREAS/{f=1} f&&$1=="100"&&$2=="13"{print "flow "$3", depth "$6", SAT DO "$9", flow Ka "$10", wind Ka "$11; exit}'; }
sums() { tr -d '\000\014' < $1 | grep -a 'Sum of decay\|Sum of settling\|Sum of outflow load\|Sum of reaeration\|quality continuity error' | awk '/continuity/{print "err "$5" |"; next} {print $(NF-1)}' | tr '\n' ' '; }
for b in build build_f6w; do for d in US SI; do
  timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat $d.$b.out </dev/null >/dev/null 2>&1
  echo "$d $b: conduit 100 at start: $(row $d.$b.out)"; done
  echo "  quality sums US: $(sums US.$b.out)"; echo "  quality sums SI: $(sums SI.$b.out)"; done
for b in build build_qs39; do timeout 120 $SWMM4_HOME/$b/swmm44h.exe US.dat u.out </dev/null >/dev/null 2>&1
  echo "US $b: quality continuity CBOD NBOD NO3-N DO POL5: $(tr -d '\000\014' < u.out | grep -a 'quality continuity error' | awk '{printf "%s ", $5}')"; done
rm -f u.out *.out
