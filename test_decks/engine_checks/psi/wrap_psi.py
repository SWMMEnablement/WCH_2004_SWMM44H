"""Rename PSI to PSI0 in PSI.FOR and add a logging PSI that calls it (unit 85: NTYPE, ALPHA, PSI)."""
import re, sys
p = sys.argv[1]; s = open(p).read().replace("\r", "")
s = re.sub(r"\bPSI\b", "PSI0", s)
s += """      FUNCTION PSI(ALPHA)
      INCLUDE 'TAPES.INC'
      INCLUDE 'HUGO.INC'
      INCLUDE 'NEW81.INC'
      PSI = PSI0(ALPHA)
      WRITE(85,'(I4,1P,2E16.8)') NTYPE(M),ALPHA,PSI
      RETURN
      END
"""
open(p, "w").write(s)
