#!/bin/sh
# Extran's alternative continuity check (findings 72, 73). scan.py lists every FORMAT whose scale factor
# reaches an F descriptor; EXAM41 (from the 2003 examples) is run on the stock build, on finding 13's
# patch, with the format fixed, and with the junction volume booked once per step; with the 2003
# folder given, all its Extran decks are compared (about 2 minutes on 2 cores).
# usage: sh engine/pscale/run.sh <WCH_2004 folder> <january5_2003_examples folder>
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; W=$1; S=$2
D=$(cd $(dirname $0); pwd); cd $D
cat fix_vleft2.sed fix_scale.sed > out13s.sed
python3 scan.py $W
sh build_multi.sh altscale OUTPUT.FOR=$D/out13s.sed >/dev/null
sh build_multi.sh altvol OUTPUT.FOR=$D/out13s.sed YROUTE.FOR=$D/fix_vol_route.sed XROUTE.FOR=$D/fix_vol_route.sed ZROUTE.FOR=$D/fix_vol_z.sed TRANSX.FOR=$D/fix_vol_transx.sed >/dev/null
sh ../build_variant.sh x_vleft2 $D/fix_vleft2.sed OUTPUT.FOR >/dev/null
R=/tmp/pscale_runs; mkdir -p $R/e41; tr -d '\032' < $S/EXAM41.DAT > $R/e41/EXAM41.DAT
for b in build build_x_vleft2 build_altscale build_altvol; do (cd $R/e41 && $SWMM4_HOME/$b/swmm44h.exe EXAM41.DAT e.out >/dev/null 2>&1
  echo "EXAM41 $b: main $(tr -d '\000\014' < e.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%, alternative volume $(tr -d '\000\014' < e.out | grep -a 'VOLUME LEFT IN SYSTEM       =' | awk '{print $(NF-2)}'), printed $(tr -d '\000\014' < e.out | grep -a 'ERROR IN CONTINUITY PERCENT =' | awk '{print $NF}')%"); done
grep -l -a '^\$EXTRAN' $S/*.DAT $S/*.dat 2>/dev/null > $R/list.txt
cat $R/list.txt | xargs -P 2 -I{} $D/runone.sh {} $SWMM4_HOME/build_x_vleft2 a $R
cat $R/list.txt | xargs -P 2 -I{} $D/runone.sh {} $SWMM4_HOME/build_altvol v $R
python3 altcheck.py $R a v
