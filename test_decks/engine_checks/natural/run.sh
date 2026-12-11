#!/bin/sh
# Transport natural channel (type 16, IDETAIL 0 and 1) against the same trapezoid as type 13.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
for d in TRAP13 NAT16 NAT16d; do timeout 60 $SWMM4_HOME/build/swmm44h.exe $d.dat $d.out </dev/null >/dev/null 2>&1
  echo "$d: $(tr -d '\000\014' < $d.out | grep -a 'MAXIMUM FLOW\|Percent flow continuity' | tr -s ' ' | tr '\n' '|')"; done
for d in NAT16 NAT16d; do echo "$d table:"; python3 table.py $d.out; done
