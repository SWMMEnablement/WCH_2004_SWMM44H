#!/bin/sh
# runone.sh <deck path> <build dir> <tag> <work root>: run one deck in a private copy of the folder
d=$1; B=$2; t=$3; R=$4; f0=$(basename $d); n=${f0%.*}
W=$R/$t/$n; rm -rf $W; mkdir -p $W; cd $W
for f in $(dirname $d)/*; do case $f in *.out|*.rpt) ;; *) tr -d '\032' < $f > $(basename $f);; esac; done
timeout 120 $B/swmm44h.exe $f0 $n.o >/dev/null 2>&1; rc=$?
tr -d '\000\014' < $n.o > $R/$t.$n.txt 2>/dev/null; echo "$n $rc" >> $R/$t.rc
cd $R; rm -rf $W
