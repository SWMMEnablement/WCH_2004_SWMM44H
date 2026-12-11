#!/bin/bash
# NHEAD's IM2 correction: stock, YNORM/YC fix, both fixes; diagnostic log of the YNORM and YC the branch uses.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
export SWMM4_HOME; sh ../build_variant.sh m2ynorm $D/fix_ynorm.sed NHEAD.FOR >/dev/null; sh ../build_variant.sh m2both $D/fix_both.sed NHEAD.FOR >/dev/null; sh ../build_variant.sh m2diag $D/diag.sed NHEAD.FOR >/dev/null
tr -d '\r' < ${WCH_2004:-$D/../../../WCH_2004}/M2INTER.FOR > m2inter.f; gfortran -std=legacy -w drv.f m2inter.f -o drv && ./drv > rs2inter.txt
echo "RS2INTER (3 ft pipe, yn 0.8, yc 1.6), 25 depth pairs: $(awk 'NR>1{n++; if($3==0.5)h++; if(min==""||$4<min)min=$4; if($4>max)max=$4} END{printf "as called %d of %d at 0.500; with YNH %.3f to %.3f", h, n, min, max}' rs2inter.txt)"
sum(){ tr -d '\000\014' < $1 | awk '/CONDUIT   MAXIMUM/{c=1} c&&$1~/^10[1-4]$/&&!s[$1]++{printf "Q%s:%s ", $1,$5} /UPPERMOST/{j=1} j&&$1~/^[1-5]$/&&NF>10{printf "J%s:%s ", $1,$6} END{print ""}'; }
for d in mildsteep steepmild drop; do
  for v in "build 0" "build 1" "build_m2ynorm 1" "build_m2both 1"; do set -- $v
    timeout 60 $SWMM4_HOME/$1/swmm44h.exe $d$2.dat $d$2.$1.out </dev/null >/dev/null 2>&1
    echo "$d IM2=$2 $1: $(sum $d$2.$1.out)"; done; done
for d in steepmild drop; do rm -f fort.86; timeout 60 $SWMM4_HOME/build_m2diag/swmm44h.exe ${d}1.dat ${d}1.diag.out </dev/null >/dev/null 2>&1
  echo "$d diag (conduit, YNORM used, YC used, YNORM true, YC true):"; python3 diag.py fort.86; done
rm -f fort.86 *.diag.out
