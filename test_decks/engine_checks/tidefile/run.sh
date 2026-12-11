#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Extran NTIDE 6 (tide from an ASCII file on NSCRAT(5)) against the same tide as an NTIDE 5 series.
# Stock; fix_dates.sed (the record's Julian date); fix_both.sed (that and a double-precision clock).
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py; S=${SWMM4_HOME:-/home/claude}
sh ../build_variant.sh td1 $D/fix_dates.sed TIDEFILE.FOR >/dev/null; sh ../build_variant.sh td2 $D/fix_both.sed TIDEFILE.FOR >/dev/null
r() { timeout 120 $S/$1/swmm44h.exe $2.dat o.out </dev/null >/dev/null 2>&1; tr -d '\000\014' < o.out > $3.txt; rm -f o.out; }
r build N5_series N5; r build N6_file N6_stock; r build_td1 N6_file N6_dates; r build_td2 N6_file N6_both
head -26 TIDE6.TXT > t.txt; mv TIDE6.TXT TIDE6_full.TXT; mv t.txt TIDE6.TXT; r build N6_file N6_oneday; mv TIDE6_full.TXT TIDE6.TXT
for f in N6_stock N6_oneday N6_dates N6_both; do
  echo "$f: $(grep -a -c 'New tide data' $f.txt) tide lines read; $(grep -a 'do not increase\|WARNING - End' $f.txt | head -1 | tr -s ' ') | against NTIDE 5: $(python3 cmp.py N5.txt $f.txt)"; done
