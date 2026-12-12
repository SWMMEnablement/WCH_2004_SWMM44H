#!/bin/sh
# build_multi.sh <name> <FILE.FOR>=<sed file> ... : copy the stock build, patch several files, relink
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"; set -e
N=$1; shift; B=$SWMM4_HOME/build_$N
rm -rf "${B:?}"; cp -r $SWMM4_HOME/build $B
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I."
for x in "$@"; do F=${x%%=*}; S=${x#*=}; (cd $B && sed -i -f $S $F && gfortran -c $FL $F -o ${F%.*}.o); done
(cd $B && gfortran -o swmm44h.exe *.o -static); echo built $B/swmm44h.exe
