#!/bin/sh
# usage: sh engine/shedqual/run.sh <stock build dir> <WCH_2004 folder>
# Finding 52: SHEDQUAL drops the first-order decay when a subcatchment drains over another.
# RUNOFF44 as shipped (base) and with subcatchment 100 sent over subcatchment 200 (NGTO 200,
# IFLOWP 3; S2S). BOD5 (decay 2/day): the quality balance's inlet load summation error.
B=$1; W=$2; D=$(cd $(dirname $0); pwd); E=$(cd $D/..; pwd); P=$(dirname $B); cd $D
tr -d '\r' < $W/RUNOFF44.doc.txt > base.dat
python3 -c "
s=open('base.dat').read()
o='H1  1   100    1    100.0   300.    20.0 .001   .04    .30      .05   .10    4.00   1.00  .34    5.0       0'
open('S2S.dat','w').write(s.replace(o,o.replace('100    1 ','100    200 ').rstrip('0')+'3'))"
sh $E/build_variant.sh shq $D/fix_shedqual.sed SHEDQUAL.FOR >/dev/null
for d in base S2S; do for b in $B $P/build_shq; do timeout 120 $b/swmm44h.exe $d.dat o.out >/dev/null 2>&1; tr -d '\000\014' < o.out > o.txt
  n=$(grep -a -n "33. INLET LOAD SUMMATION ERROR" o.txt | head -1 | cut -d: -f1)
  echo "$d $(basename $b): BOD5 15d decay $(grep -a '15d.REMOVE BY 1st' o.txt | head -1 | awk '{print $7}'), 18 to inlets $(grep -a '18. TOTAL LOAD TO INLETS' o.txt | awk '{print $7}'), 33 summation error $(sed -n "$((n+1))p" o.txt | awk '{print $3}')%"; done; done
rm -f o.out o.txt
