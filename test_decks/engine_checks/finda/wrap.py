"""Log PSI (unit 85: NTYPE, ALPHA, PSI) and FINDA (unit 83: NTYPE, PS, AA/AFULL) on every call."""
import re, sys
b = sys.argv[1]
s = open(b + "/PSI.FOR").read().replace("\r", ""); s = re.sub(r"\bPSI\b", "PSI0", s)
s += """      FUNCTION PSI(ALPHA)
      INCLUDE 'TAPES.INC'
      INCLUDE 'HUGO.INC'
      INCLUDE 'NEW81.INC'
      PSI = PSI0(ALPHA)
      WRITE(85,'(I4,1P,2E16.8)') NTYPE(M),ALPHA,PSI
      RETURN
      END
"""
open(b + "/PSI.FOR", "w").write(s)
s = open(b + "/FINDA.FOR").read().replace("\r", ""); s = s.replace("SUBROUTINE FINDA(PS,AA)", "SUBROUTINE FINDA0(PS,AA)", 1)
s += """      SUBROUTINE FINDA(PS,AA)
      INCLUDE 'TAPES.INC'
      INCLUDE 'TABLES.INC'
      INCLUDE 'HUGO.INC'
      INCLUDE 'NEW81.INC'
      INCLUDE 'FLODAT.INC'
      INCLUDE 'NEWTR.INC'
      PSS = PS
      CALL FINDA0(PS,AA)
      WRITE(83,'(I4,1P,2E16.8)') NTYPE(M),PSS,AA/AFULL(M)
      RETURN
      END
"""
open(b + "/FINDA.FOR", "w").write(s)
