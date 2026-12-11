#!/bin/sh
# Stage 35: does a tighter surcharge iteration give a better answer? Every Extran deck of January 2003
# is run as written and with ITMAX 300 and SURTOL a tenth of its own (tighten.py), under its own ISOL
# (152 of 164 use 1, YROUTE) and with ISOL 0 everywhere (setisol.py). courant.py reads the Courant
# summary Extran prints at the end of each run. itlog.sed logs every surcharge iteration to unit 87;
# fix_abs.sed makes the convergence test sum |SUMQS| instead of SUMQS (tried, not adopted).
# Writes table.csv (one row per deck) beside results.txt.
# usage: sh run.sh <january5_2003_examples>   (about 4 minutes on 2 cores)
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; export SWMM4_HOME; S=$1
D=$(cd $(dirname $0); pwd); cd $D; E=$(cd $D/..; pwd); B=$SWMM4_HOME/build
[ -d "$S" ] || { echo "usage: sh run.sh <january5_2003_examples>"; exit 1; }
sh $E/pscale/build_multi.sh itlog XROUTE.FOR=$D/itlog.sed YROUTE.FOR=$D/itlog.sed >/dev/null
sh $E/pscale/build_multi.sh itabs XROUTE.FOR=$D/itlog.sed YROUTE.FOR=$D/itlog.sed XROUTE.FOR=$D/fix_abs.sed YROUTE.FOR=$D/fix_abs.sed >/dev/null
sh $E/pscale/build_multi.sh itds XROUTE.FOR=$D/itlog.sed YROUTE.FOR=$D/itlog.sed BOUND.FOR=$E/dqdh/fix_dqdh_sub.sed >/dev/null
W=$D/work; rm -rf "${W:?}"; mkdir -p $W/runs
for v in w t z zt; do mkdir -p $W/ex_$v; for f in $S/*; do tr -d '\032' < "$f" > "$W/ex_$v/$(basename "$f")"; done; done
grep -l -a '^\$EXTRAN' $S/*.DAT $S/*.dat 2>/dev/null > $W/list.txt
for f in $(cat $W/list.txt); do b=$(basename $f)
  python3 tighten.py $f $W/ex_t/$b 300 /10 >/dev/null
  python3 setisol.py $f $W/ex_z/$b 0
  python3 tighten.py $W/ex_z/$b $W/ex_zt/$b 300 /10 >/dev/null; done
for v in w t z zt; do sed "s#^$S#$W/ex_$v#" $W/list.txt > $W/list_$v.txt
  cat $W/list_$v.txt | xargs -P 2 -I{} $E/pscale/runone.sh {} $B $v $W/runs; done
for f in $W/runs/w.*.txt; do cp $f $W/runs/s.${f#$W/runs/w.}; done
echo "== solvers in the $(wc -l < $W/list.txt) decks (ISOL of each Extran block)"
python3 isol.py $(cat $W/list.txt) | awk '{print $2}' | sort | uniq -c
echo "== main continuity, as written against ITMAX 300 and SURTOL / 10"
python3 spread.py $W/runs "own ISOL:w:t" "ISOL 0 everywhere:z:zt"
python3 courant.py $W/runs w > $W/courant.txt
python3 - $W <<'PY'
import sys, re, os
W = sys.argv[1]; R = W + "/runs"
def cont(p):
    if not os.path.exists(p): return None
    c = re.findall(r'ERROR IN CONTINUITY, PERCENT\s*=?\s*(-?[\d.]+)', open(p, errors='replace').read())
    return float(c[-1]) if c else None
cour = {l.split()[0]: float(l.split()[1]) for l in open(W + "/courant.txt")}
for lab in ("over 1 minute above the Courant step", "never above it for 1 minute"):
    names = [n for n in cour if (cour[n] > 1) == lab.startswith("over")]
    mv = sum(1 for n in names if cont(f"{R}/w.{n}.txt") is not None and cont(f"{R}/t.{n}.txt") is not None and abs(cont(f"{R}/t.{n}.txt") - cont(f"{R}/w.{n}.txt")) > 1)
    print(f"decks with a conduit {lab}: {len(names)}; moved more than 1 point when tightened: {mv}")
PY
python3 - $W $D/table.csv <<'PY2'
import sys, re, os
W, out = sys.argv[1], sys.argv[2]; R = W + "/runs"
def cont(p):
    if not os.path.exists(p): return ""
    c = re.findall(r'ERROR IN CONTINUITY, PERCENT\s*=?\s*(-?[\d.]+)', open(p, errors='replace').read())
    return c[-1] if c else ""
cour = {l.split()[0]: l.split()[1] for l in open(W + "/courant.txt")}
with open(out, "w") as f:
    f.write("deck,courant_minutes,as_written,tightened,isol0,isol0_tightened\n")
    for n in sorted(cour):
        f.write(",".join([n, cour[n]] + [cont(f"{R}/{v}.{n}.txt") for v in ("w", "t", "z", "zt")]) + "\n")
PY2
echo "== four decks that move: surcharge steps, steps ending unconverged, iterations (own ISOL)"
for n in mswmm_surcharge_example1_1 STEEP_adverse_example_1 CRITICAL_UPSTREAM_DOWNSTREAM_EXAMPLE EXAM25A; do
  for v in w t; do d=$(ls $W/ex_$v | grep -i "^$n\.dat$" | head -1); (cd $W/ex_$v && rm -f fort.87 o.out
    timeout 120 $SWMM4_HOME/build_itlog/swmm44h.exe $d o.out </dev/null >/dev/null 2>&1
    c=$(tr -d '\000\014' < o.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | tail -1 | awk '{print $(NF-1)}')
    rm -f o.out; timeout 120 $SWMM4_HOME/build_itabs/swmm44h.exe $d o.out </dev/null >/dev/null 2>&1
    a=$(tr -d '\000\014' < o.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | tail -1 | awk '{print $(NF-1)}')
    echo "$n $([ $v = w ] && echo 'as written' || echo tightened): $c%, $(python3 $D/itstats.py fort.87); with |SUMQS| test $a%"
    rm -f fort.87 o.out); done; done
echo "== STEEP_adverse_example_1: main continuity by ISOL, ITMAX and SURTOL (the deck has 0.25)"
d=$(ls $W/ex_w | grep -i '^STEEP_adverse_example_1\.dat$'); for isol in 0 1 2; do for it in 30 300; do line="ISOL $isol ITMAX $it:"
  for tol in 0.25 0.05 0.025 0.005; do python3 tighten.py $W/ex_w/$d $W/y.dat $it $tol >/dev/null; python3 setisol.py $W/y.dat $W/x.dat $isol
    (cd $W && rm -f o.out && timeout 120 $B/swmm44h.exe x.dat o.out </dev/null >/dev/null 2>&1)
    line="$line SURTOL $tol $(tr -d '\000\014' < $W/o.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | tail -1 | awk '{print $(NF-1)}')% |"; done; echo "$line"; done; done
echo "== T2 as made (ISOL 0): steps ending unconverged, stock and with fix_dqdh_sub, both submergence options"
for sub in 0 1; do sed "s/^G1  30  41  2  2.0  10.0  8.0  3.33  0 /G1  30  41  2  2.0  10.0  8.0  3.33  $sub /" $D/../../made_up/T2.dat > $W/v.dat
  for b in itlog itds; do (cd $W && rm -f fort.87 t.out && $SWMM4_HOME/build_$b/swmm44h.exe v.dat t.out </dev/null >/dev/null 2>&1
    echo "ISUBEQ $sub, $b: $(tr -d '\000\014' < t.out | grep -a 'ERROR IN CONTINUITY, PERCENT' | awk '{print $(NF-1)}')%; $(python3 $D/itstats.py fort.87)"); done; done
rm -rf "${W:?}"
