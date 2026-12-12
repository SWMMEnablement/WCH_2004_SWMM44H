s/^      IF(QI(M).EQ.0.0.AND.Q(M,2,1).LE.QMINRTE) THEN$/      IF(QI(M).EQ.0.0.AND.Q(M,2,1).LE.QMINRTE.AND.A(M,1,1)+A(M,2,1).LE.1.0E-6*AFULL(M)) THEN/
s/^                   IF(QI(M).EQ.0.0.AND.Q(M,2,1).LE.QMINRTE) THEN$/                   IF(QI(M).EQ.0.0.AND.Q(M,2,1).LE.QMINRTE.AND.A(M,1,1)+A(M,2,1).LE.1.0E-6*AFULL(M)) THEN/
