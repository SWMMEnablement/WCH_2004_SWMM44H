#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# Extran head-dependent gated orifices (F4): rectangular (23) and circular (21) gates, fixed controls;
# stock and fix_ogates.sed (AOLD set in the rectangular branch). Output compared byte for byte.
D=$(cd $(dirname $0); pwd); cd $D; python3 make_decks.py; sh ../build_variant.sh og $D/fix_ogates.sed OGATES.FOR >/dev/null
mkdir -p runs; cd runs; cp ../*.dat .
for d in G_rect G_circ N_rect N_circ; do for b in build build_og; do timeout 120 $SWMM4_HOME/$b/swmm44h.exe $d.dat $d.$b.out </dev/null >/dev/null 2>&1; done
  if cmp -s <(tr -d '\000\014' < $d.build.out | grep -av "Time\|Date\|Elapsed\|named") <(tr -d '\000\014' < $d.build_og.out | grep -av "Time\|Date\|Elapsed\|named"); then s=identical; else s=differ; fi
  echo "$d: stock and patched outputs $s; continuity $(tr -d '\000\014' < $d.build.out | grep -a 'ERROR IN CONTINUITY' | head -1 | tr -s ' ')"; done
