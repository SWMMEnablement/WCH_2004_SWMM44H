#!/bin/sh
# usage: sh engine/tempk/run.sh <stock build dir>
# Finding 53: Temp block, NWS TD-3200 input (IFORM 0) with KTYPE 5 (evaporation and wind).
# A made-up year of TMAX, TMIN, EVAP and WDMV records for station 080025 (NWS3200.DAT).
B=$1; D=$(cd $(dirname $0); pwd); E=$(cd $D/..; pwd); P=$(dirname $B); cd $D; python3 make_decks.py
sh $E/build_variant.sh k5 $D/fix_ktype5.sed GTCOLD.FOR >/dev/null
for k in 1 5 6; do for b in $B $P/build_k5; do rm -f tk$k.int; timeout 60 $b/swmm44h.exe K$k.dat o.out >/dev/null 2>&1; tr -d '\000\014' < o.out > o.txt
  echo "KTYPE $k $(basename $b): evaporation tables $(grep -a -c 'DAILY EVAPORATION' o.txt), wind tables $(grep -a -c 'DAILY WIND' o.txt), interface file $(stat -c %s tk$k.int) bytes"; done; done
rm -f o.out o.txt tk*.int
