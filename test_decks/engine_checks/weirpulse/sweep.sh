#!/bin/sh
# Finding 74: T2 with the creek held at 1 cfs (no backwater, no gate action), weir without a gate
# (KWEIR 1). The weir crest is swept across the 2 ft pipe's crown; manhole area (AMEN) and ISOL varied.
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); tr -d '\r' < $D/../../made_up/T2.dat > T2_src.dat
printf "342a\\\\\n        IF(I.EQ.1) WRITE(86,'(F10.1,I3,5F10.4,F10.3)') T,IT,Y1,Y2,CREST,HEADW,DIR,QP(LINK)\n" > wlog.sed
sh $E/pscale/build_multi.sh wlog BOUND.FOR=$D/wlog.sed >/dev/null
python3 - <<'PY'
s = open("T2_src.dat").read().split("\n"); out = []
for l in s:
    if l.startswith("K3 "):
        t = l.split(); t[3] = "1.0"; l = "K3  " + "  ".join(t[1:])
    out.append(l.replace("G1  30  41  2 ", "G1  30  41  1 "))
open("low.dat", "w").write("\n".join(out))
PY
row() { tr -d '\000\014' < t.out > t.txt; echo "continuity $(grep -a 'ERROR IN CONTINUITY, PERCENT' t.txt | awk '{print $(NF-1)}')%, junction 30 max $(grep -a -E '^ +30 +115.00' t.txt | tail -1 | awk '{print $6}') ft, outfalls 33 / 42 $(grep -a -A6 'JUNCTION  OUTFLOW' t.txt | awk '$1==33{print $2}') / $(grep -a -A6 'JUNCTION  OUTFLOW' t.txt | awk '$1==42{print $2}') ft3, largest weir flow $(awk 'BEGIN{m=0}{if($8>m)m=$8}END{print m}' fort.86) cfs"; }
echo "inflow: junction 30 356,400 ft3, junction 40 43,200 ft3; pipe 301 crown 2.0 ft above junction 30's invert"
for cr in 1.0 1.5 1.9 2.0 2.5; do sed "s/^G1  30  41  1  2.0 /G1  30  41  1  $cr /" low.dat > x.dat; rm -f fort.86
  $SWMM4_HOME/build_wlog/swmm44h.exe x.dat t.out >/dev/null 2>&1; echo "crest $cr ft: $(row)"; done
for am in 50 200 1000; do for isol in 0 1; do sed "s/^B2     0     0     12.57/B2     0     0     $am/; s/^B0  0 /B0  $isol /" low.dat > x.dat; rm -f fort.86
  $SWMM4_HOME/build_wlog/swmm44h.exe x.dat t.out >/dev/null 2>&1; echo "crest 2.0 ft, AMEN $am ft2, ISOL $isol: $(row)"; done; done
sed "s/^B1   4320  10.0   0.0   1    4320/B1   43200  1.0   0.0   1    43200/" low.dat > x.dat; rm -f fort.86
$SWMM4_HOME/build_wlog/swmm44h.exe x.dat t.out >/dev/null 2>&1; echo "crest 2.0 ft, 1 s step: $(row)"
rm -f fort.86; $SWMM4_HOME/build_wlog/swmm44h.exe low.dat t.out >/dev/null 2>&1; echo "crest 2.0 ft, 10 s step, weir calls at 7200-7210 s (time, IT, Y1, Y2, crest, head, dir, flow):"; awk '$1>=7200 && $1<=7210' fort.86
rm -f x.dat t.out t.txt fort.86 low.dat T2_src.dat wlog.sed
