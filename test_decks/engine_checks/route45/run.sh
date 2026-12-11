#!/bin/sh
# Finding 45, a trial patch: when ROUTE falls back (zero or full flow, or the old values), the
# balance it leaves unmet (normalized: PS + C1*ALPHA + C2) is carried into the conduit's next time
# step (fix_carry.sed). Run on the lift-station decks of engine/tstor and on the 2003 Transport decks.
# usage: sh engine/route45/run.sh <january5_2003_examples folder>
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd)
sh $E/pscale/build_multi.sh carry ROUTE.FOR=$D/fix_carry.sed >/dev/null
sh $E/pscale/build_multi.sh lift TRANS.FOR=$D/fix_liftinit.sed >/dev/null
sh $E/pscale/build_multi.sh carrylift ROUTE.FOR=$D/fix_carry.sed TRANS.FOR=$D/fix_liftinit.sed >/dev/null
(cd $D && PYTHONPATH=$E/tstor python3 make_lift.py >/dev/null 2>&1; for d in L_500 L_2000 L_8000 L_8000_6h; do
  echo "$d: $(for b in build build_lift build_carry build_carrylift; do yes go | timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out >/dev/null 2>&1; printf '%s %s%% | ' $b $(tr -d '\000\014' < o.out | grep -a 'Percent flow continuity' | tr -s ' ' | cut -d' ' -f6); done)"; done; rm -f o.out)
R=/tmp/route45_runs; mkdir -p $R; grep -l -a '^\$TRANSPORT' $S/*.DAT $S/*.dat 2>/dev/null > $R/list.txt
cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $SWMM4_HOME/build s $R
cat $R/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $SWMM4_HOME/build_carry c $R
python3 compare.py $R s c
