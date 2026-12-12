#!/bin/bash
# Extran B9 flow file (WRTFLOW): volumes against Extran's outflow, and the date of the leading record.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
export SWMM4_HOME; sh ../build_variant.sh b9fix $D/fix_dates.sed WRTFLOW.FOR >/dev/null
for st in 19961231 19951231; do sed "s/B1   8640  10.0   0.0 /B1   8640  10.0   23.916667 /; s/19940101/$st/" bin_all.dat > late$st.dat; done
for b in build build_b9fix; do echo "== $b"
  for d in asc_all asc_wet bin_all bin_wet late19961231 late19951231; do rm -f scrat3.sav
    timeout 60 $SWMM4_HOME/$b/swmm44h.exe $d.dat $d.out </dev/null >/dev/null 2>&1; mv scrat3.sav $d.b9
    echo "$d: outflow $(tr -d '\000\014' < $d.out | grep -a 'TOTAL SYSTEM OUTFLOW' | awk '{print $6}') | $(python3 b9file.py $d.b9)"; done; done
