#!/bin/sh
# Run the made-up test decks on a stock build and, if given, a patched build of SWMM 4.4H.
# usage: sh run.sh <stock build dir> [<patched build dir>]
# A stock build comes from ../../build_swmm44h.sh WCH_2004 <dir>.
S=$1; P=${2:-$1}; D=$(cd $(dirname $0); pwd); cd $D
for n in T1 T1_ctl T2 T3 T3_11 T4_ft2 T4_ac T5_x T5_z T6; do
  echo "=== $n"
  $S/swmm44h.exe $n.dat s.out >/dev/null 2>&1; tr -d '\000\014' < s.out > s.txt
  $P/swmm44h.exe $n.dat p.out >/dev/null 2>&1; tr -d '\000\014' < p.out > p.txt
  python3 compare.py s.txt p.txt
done
rm -f s.out p.out s.txt p.txt scrat3.sav
