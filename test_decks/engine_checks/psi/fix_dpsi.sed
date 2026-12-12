s/^                       DPSI = DPSI \* P7(M)$/                       DPSI = DPSI * P7(M)*AFULL(M)\/(3.1415927*GEOM3(M)**2)/
s/^      IF(NTPE.EQ.12) DPSI = DPSI \* P7(M)$/      IF(NTPE.EQ.12) DPSI = DPSI * P7(M)*AFULL(M)\/(3.1415927*GEOM3(M)**2)/
s/^                    D2   = SQRT(GEOM2(M) \*\* 0.5 + AA \/ GEOM3(M))/                    D2   = SQRT(0.25*GEOM2(M)**2 + AA\/GEOM3(M))/
