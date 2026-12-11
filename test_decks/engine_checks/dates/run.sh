#!/bin/sh
: "${SWMM4_HOME:?set SWMM4_HOME to the folder that holds build/, made by build_swmm44h.sh}"
# JDATE, KDATE and DATED for every day 1890-2110 against Python's calendar.
D=$(cd $(dirname $0); pwd); cd $D; B=${1:-$SWMM4_HOME/build}
FL="-std=legacy -fdec -fallow-argument-mismatch -ffixed-line-length-none -fno-automatic -finit-local-zero -w -O1"
cp drive.f /tmp/drive.f; (cd $B && gfortran $FL -I. /tmp/drive.f JDATE.FOR KDATE.FOR DATED.FOR -o /tmp/drive); /tmp/drive > out.txt
python3 - <<'PY'
import datetime, collections
c = collections.Counter(); yrs = collections.Counter(); k0 = None
for line in open("out.txt"):
    y, m, d, j, k, mo, nd = map(int, line.split())
    try: dt = datetime.date(y, m, d)
    except ValueError: c["29 Feb accepted in a non-leap year"] += 1; yrs[y] += 1; continue
    if j != dt.timetuple().tm_yday: c["JDATE day of year wrong"] += 1; yrs[y] += 1
    if (mo, nd) != (m, d): c["DATED month/day wrong"] += 1
    if y > 1900 and y < 2100:
        if k0 is None: k0 = k - dt.toordinal()
        if k - dt.toordinal() != k0: c["KDATE spacing wrong 1901-2099"] += 1
print(dict(c)); print("years affected:", sorted(yrs))
PY
