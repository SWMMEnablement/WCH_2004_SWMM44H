#!/bin/sh
# Stage 38: a fix for finding 45. When ROUTE falls back (zero flow, full flow or the last step's
# values), the downstream point it picks misses the weighted four-point balance. fix_upbal_all.sed
# keeps that point and moves the upstream area A12 by the residual over DXDT*(1-WT), which closes
# the balance exactly (Lean: Stage31.upbal_closes). fix_upbal.sed does it for the zero fallback only.
# fbinstr.sed logs each fallback's residual volume to unit 87 (fbsum.py adds them up).
# usage: sh run.sh <january5_2003_examples>   (about 3 minutes on 2 cores)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build
[ -d "$S" ] || { echo "usage: sh run.sh <january5_2003_examples>"; exit 1; }
sh $E/pscale/build_multi.sh upbal ROUTE.FOR=$D/fix_upbal.sed >/dev/null
sh $E/pscale/build_multi.sh uball ROUTE.FOR=$D/fix_upbal_all.sed >/dev/null
sh $E/pscale/build_multi.sh fbi ROUTE.FOR=$D/fbinstr.sed >/dev/null
sh $E/pscale/build_multi.sh lift TRANS.FOR=$E/route45/fix_liftinit.sed >/dev/null
sh $E/pscale/build_multi.sh ubl ROUTE.FOR=$D/fix_upbal_all.sed TRANS.FOR=$E/route45/fix_liftinit.sed >/dev/null
sh $E/pscale/build_multi.sh carry ROUTE.FOR=$E/route45/fix_carry.sed >/dev/null
W=$D/work; rm -rf "${W:?}"; mkdir -p $W/runs
tr -d '\032\r' < $(ls $S/* | grep -i '/TRANS37\.dat$') > $W/t37.dat
flow() { (cd $W && rm -f o.out && yes go 2>/dev/null | timeout 120 $1/swmm44h.exe $2 o.out >/dev/null 2>&1
  tr -d '\000\014' < o.out | grep -a 'Percent flow continuity error' | sed 's/.*error\.*//' | awk '{printf "%s%% ", $1}'); }
echo "== TRANS37 flow continuity: stock | carry (stage 32) | zero fallback only | every fallback"
for q0 in 1.0 5.0; do for sl in 0.01 0.1 1.0; do
  sed "s/^R1  0.0             1.0 /R1  0.0             $q0 /; s/^R1  2.0             1.0 /R1  2.0             $q0 /; s/^R1  3.0             1.0 /R1  3.0             $q0 /; s/^E1  2000  1000   0      0      15  1000. 9.0  0.01 /E1  2000  1000   0      0      15  1000. 9.0  $sl /" $W/t37.dat > $W/u.dat
  echo "base flow $q0 cfs, slope $sl: $(flow $B u.dat)| $(flow ${B}_carry u.dat)| $(flow ${B}_upbal u.dat)| $(flow ${B}_uball u.dat)"; done; done
echo "== TRANS37, stock: what each fallback leaves unbalanced (last call of each step), against an inflow of 367,200 ft3"
for sl in 0.01 0.1 1.0; do sed "s/^E1  2000  1000   0      0      15  1000. 9.0  0.01 /E1  2000  1000   0      0      15  1000. 9.0  $sl /" $W/t37.dat > $W/u.dat
  (cd $W && rm -f fort.87 o.out && $SWMM4_HOME/build_fbi/swmm44h.exe u.dat o.out </dev/null >/dev/null 2>&1
   echo "slope $sl: $(tr -d '\000\014' < o.out | grep -a 'Percent flow continuity error' | sed 's/.*error\.*//' | awk '{print $1}')%; $(python3 $D/fbsum.py fort.87)"); done
echo "== lift-station decks (route45/make_lift.py): stock | lift patch (finding 44) | carry + lift | every fallback | every fallback + lift"
(cd $E/route45 && PYTHONPATH=$E/tstor python3 make_lift.py >/dev/null 2>&1; for d in L_500 L_2000 L_8000 L_8000_6h; do
  line="$d:"; for b in build build_lift build_carrylift build_uball build_ubl; do [ -x $SWMM4_HOME/$b/swmm44h.exe ] || sh $E/pscale/build_multi.sh carrylift ROUTE.FOR=$E/route45/fix_carry.sed TRANS.FOR=$E/route45/fix_liftinit.sed >/dev/null
    yes go 2>/dev/null | timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat o.out >/dev/null 2>&1
    line="$line $(tr -d '\000\014' < o.out | grep -a 'Percent flow continuity' | sed 's/.*error\.*//' | awk '{print $1}')% |"; done; echo "$line"; done; rm -f o.out)
echo "== the 2003 Transport decks: stock against every fallback"
grep -l -a '^\$TRANSPORT' $S/*.DAT $S/*.dat 2>/dev/null > $W/list.txt
cat $W/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $B s $W/runs
cat $W/list.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} ${B}_uball p $W/runs
python3 $E/route45/compare.py $W/runs s p
python3 $D/peaks.py $W/runs | sed -n '1,4p'
python3 - $W/runs $D/table.csv <<'PY'
import sys, re, os, glob
R, out = sys.argv[1], sys.argv[2]
cont = lambda f: [float(x) for x in re.findall(r"Percent flow continuity error\.+\s*(\S+)", open(f, errors="ignore").read(), re.I)]
with open(out, "w") as fo:
    fo.write("deck,run,stock,patched\n")
    for f in sorted(glob.glob(f"{R}/s.*.txt")):
        n = os.path.basename(f)[2:-4]; g = f"{R}/p.{n}.txt"
        if not os.path.exists(g): continue
        a, b = cont(f), cont(g)
        if a and len(a) == len(b):
            for i, (x, y) in enumerate(zip(a, b)): fo.write(f"{n},{i},{x},{y}\n")
PY
echo "== made-up Transport decks in engine/: stock against every fallback"
for f in $(cd $E && grep -l -a '^\$TRANSPORT' */*.dat */*/*.dat 2>/dev/null | grep -v -E '/runs|/work'); do
  d=$E/$(dirname $f); b=$(basename $f); r="$f:"
  for x in $B ${B}_uball; do r="$r $( (cd $d && rm -f ub_o.out && yes go 2>/dev/null | timeout 120 $x/swmm44h.exe $b ub_o.out >/dev/null 2>&1
      tr -d '\000\014' < ub_o.out 2>/dev/null | grep -a 'Percent flow continuity' | sed 's/.*error\.*//' | awk '{printf "%s ", $1}'; rm -f ub_o.out) )|"; done; echo "$r"; done > $W/made.txt 2>/dev/null
python3 - $W/made.txt <<'PY'
import sys, statistics
rows = []
for l in open(sys.argv[1]):
    name, rest = l.split(":", 1); parts = rest.split("|")
    a = [float(x) for x in parts[0].split()]; b = [float(x) for x in parts[1].split()]
    if a and len(a) == len(b): rows += [(name, i, x, y) for i, (x, y) in enumerate(zip(a, b))]
ch = [r for r in rows if abs(r[2] - r[3]) > 0.0005]
print(f"{len(rows)} runs; changed {len(ch)}: closer to zero {sum(abs(r[3]) < abs(r[2]) for r in ch)}, further {sum(abs(r[3]) > abs(r[2]) for r in ch)}")
print("median |error| %.3f -> %.3f" % (statistics.median(abs(r[2]) for r in rows), statistics.median(abs(r[3]) for r in rows)))
for r in sorted(ch, key=lambda r: abs(r[3]) - abs(r[2]), reverse=True)[:3]: print("  furthest: %-28s run %d: %.3f -> %.3f" % r)
PY
rm -rf "${W:?}"
