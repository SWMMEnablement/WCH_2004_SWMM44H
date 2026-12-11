"""Rename DPSI to DPSI0 in DPSI.FOR and add a logging DPSI (unit 84: NTYPE, ALPHA, DPSI)."""
import re, sys
p = sys.argv[1]; s = open(p).read().replace("\r", "")
s = re.sub(r"\bDPSI\b", "DPSI0", s)
s += """      FUNCTION DPSI(ALPHA)
      INCLUDE 'TAPES.INC'
      INCLUDE 'HUGO.INC'
      INCLUDE 'NEW81.INC'
      DPSI = DPSI0(ALPHA)
      WRITE(84,'(I4,1P,2E16.8)') NTYPE(M),ALPHA,DPSI
      RETURN
      END
"""
open(p, "w").write(s)
