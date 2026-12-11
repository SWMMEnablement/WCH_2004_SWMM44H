#!/bin/bash
# Transport SLOP: a closed two-element loop, stock and with the flag reset removed.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
export SWMM4_HOME; sh ../build_variant.sh slopfix $D/fix_reset.sed SLOP.FOR >/dev/null
for b in build build_slopfix; do for d in main loop; do
  timeout 60 $SWMM4_HOME/$b/swmm44h.exe $d.dat $d.$b.out </dev/null > $d.$b.con 2>&1; rc=$?
  echo "$b $d: exit $rc; $(grep -a -c 'ORDER FOR A ELEMENT' $d.$b.out) order errors; $(grep -a -o 'Segmentation fault\|ERROR IN MODEL CONNECTIVITY' $d.$b.con | head -1); $(tr -d '\000\014' < $d.$b.out | grep -a 'Percent flow continuity' | tr -s ' ')"
done; done
