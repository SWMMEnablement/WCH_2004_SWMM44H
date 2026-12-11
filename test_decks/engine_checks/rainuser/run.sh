#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Group 5: Rain block, user format (IFORM 3), rainfall last (F7 = 7) or first (F7 = 1).
# Stock, and fix_first.sed (the start-date scan in G3RAIN reads the rainfall first when F7 = 1).
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py; sh ../build_variant.sh g3 $D/fix_first.sed G3RAIN.FOR >/dev/null
for b in build build_g3; do for d in U_last U_first_doc U_first_less1; do
  timeout 30 $SWMM4_HOME/$b/swmm44h.exe $d.dat $d.$b.out </dev/null >/dev/null 2>&1
  t=$(tr -d '\000\014' < $d.$b.out)
  echo "$b $d: $(echo "$t" | grep -a 'Total precipitation\|ERROR DURING READ' | head -1 | tr -s ' ') | first storm: $(echo "$t" | sed -n '/S  T  O  R  M    E  V  E  N  T/,/Grand/p' | grep -a -E '^ +[0-9]+ ' | head -1 | tr -s ' ')"
done; done
