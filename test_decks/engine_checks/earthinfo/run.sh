#!/bin/sh
# Rain block, EarthInfo files (G9RAIN), from the sample lines at the end of RAIN.doc.txt:
# raw 15-min (IFORM 9) and hourly (IFORM 10), then the processed files they write (IFORM 11, 12).
# Finding 75: IFORM 11/12 lose the first record (fix_first_record.sed). Finding 76: adding an hourly
# EarthInfo gage to an existing interface file stops on an inverted interval test (fix_hourly_check.sed).
# usage: sh engine/earthinfo/run.sh <WCH_2004 folder>
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; W=$1
D=$(cd $(dirname $0); pwd); cd $D
python3 make_decks.py $W/RAIN.doc.txt
sh ../build_variant.sh g9 $D/fix_first_record.sed G9RAIN.FOR >/dev/null
sh ../build_variant.sh rh $D/fix_hourly_check.sed RAIN.FOR >/dev/null
tot() { tr -d '\000\014' < $1 | grep -a ' Total\*' | head -1 | awk '{print $2}'; }
nst() { tr -d '\000\014' < $1 | grep -a -A12 '  --    ----' | grep -c '/19'; }
for b in build build_g9; do for d in YB9 EU10 YB11 EU12; do rm -f $d.INT
  timeout 60 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out </dev/null >/dev/null 2>&1
  echo "$b $d: $(tot o.out) in, $(nst o.out) storms$( [ $d = YB9 ] || [ $d = EU10 ] && tr -d '\000\014' < o.out | grep -a -A9 '  --    ----' | sed -n 2,3p | tr -s ' ' | sed 's/^/ |/' | tr '\n' ' ')"; done; done
for b in build build_rh; do for d in YB9 EU10; do rm -f $d.INT
  timeout 60 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out </dev/null >/dev/null 2>&1
  timeout 60 $SWMM4_HOME/$b/swmm44h.exe $d.dat o2.out </dev/null > c.txt 2>&1
  echo "$b $d, second gage added to the file: $(tot o2.out) in, stations $(tr -d '\000\014' < o2.out | grep -a 'Number of precipitation stations' | awk '{print $(NF-1)}')$(grep -a -m1 'ERROR. Time interval' c.txt | sed 's/^/ /')"; done; done
rm -f o.out o2.out c.txt *.INT YB_PROC.TXT EU_PROC.TXT YB_NONE.TXT EU_NONE.TXT
