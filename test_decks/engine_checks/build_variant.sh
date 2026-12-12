#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# build_variant.sh <name> <sed-script-file> <FILE.FOR> : copy stock build, patch one file, relink
set -e
N=$1; S=$2; F=$3
B=$SWMM4_HOME/build_$N
rm -rf $B; cp -r $SWMM4_HOME/build $B; cd $B
sed -i -f $S $F
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1 -I."
gfortran -c $FL $F -o ${F%.*}.o
gfortran -o swmm44h.exe *.o -static
echo built $B/swmm44h.exe
