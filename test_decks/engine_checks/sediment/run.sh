#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Extran pipe sediment: 4-ft pipe, SEDEPTH 0 or 2 ft, steady 2, 5, 10 cfs; junction 1 depth at the end,
# against normal depths for the true section and for the section SEDEPTH1 builds (normal.py).
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
for f in S_2_0 S_2_2 S_5_0 S_5_2 S_10_0 S_10_2; do timeout 120 $SWMM4_HOME/build/swmm44h.exe $f.dat $f.out </dev/null >/dev/null 2>&1
  tr -d '\000\014' < $f.out > t.txt; n=$(grep -an "FINAL MODEL CONDITION" t.txt | cut -d: -f1)
  echo "$f (Q cfs, sediment ft): junction 1 $(sed -n "$((n+1)),$((n+12))p" t.txt | grep -aE '^ +1/' | head -1 | awk '{print $2, "ft deep"}')"; done; rm -f t.txt
python3 normal.py
