#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Stage 24: STRT settling velocities in SI. Builds $SWMM4_HOME/build_psi (stock + VS log on unit 87)
# and $SWMM4_HOME/build_psfix (fix_vis.sed + the same log), runs PS_us and PS_si.
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py
sh ../build_variant.sh psi $D/instr.sed STRT.FOR >/dev/null
cat instr.sed fix_vis.sed > fixinstr.sed; sh ../build_variant.sh psfix $D/fixinstr.sed STRT.FOR >/dev/null
mkdir -p runs; cd runs
for b in psi psfix; do for d in PS_us PS_si; do
  rm -f fort.87; timeout 60 $SWMM4_HOME/build_$b/swmm44h.exe ../$d.dat $d.$b.out </dev/null >/dev/null 2>&1
  mv fort.87 $d.$b.vs 2>/dev/null
  echo "== $b $d  steps logged: $(wc -l < $d.$b.vs)"; sed -n '1p;2p;3p;10p;$p' $d.$b.vs
  tr -d '\000\014' < $d.$b.out | grep -a -A4 "^ *1   INFLOW,TOTAL" | grep -a "INFLOW,TOTAL\|TREATED\|RESIDUAL"
done; done
echo "2003 corpus: no STORAGE deck sets IPART 1 (STRT1-5); all are US units."
