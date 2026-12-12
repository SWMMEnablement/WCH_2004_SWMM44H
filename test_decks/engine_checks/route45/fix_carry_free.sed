46i\
      DIMENSION CARRY(NET),RNEWC(NET),TSTEP(NET)\
      SAVE CARRY,RNEWC,TSTEP
169a\
      IF(TIME.NE.TSTEP(M)) THEN\
         CARRY(M) = RNEWC(M)\
         TSTEP(M) = TIME\
         ENDIF\
      RNEWC(M) = 0.0\
      IF(KFULL.EQ.1) CARRY(M) = 0.0\
      C2    = C2 + CARRY(M)
280a\
      IF(TIME.NE.TSTEP(M)) THEN\
         CARRY(M) = RNEWC(M)\
         TSTEP(M) = TIME\
         ENDIF\
      RNEWC(M) = 0.0\
      IF(KFULL.EQ.1) CARRY(M) = 0.0\
      C2    = C2 + CARRY(M)
210i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
221i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
231i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
401i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
408i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
414i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
502i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
510i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
516i\
      RNEWC(M) = Q(M,2,2)/QFULL(M) + C1(M)*A(M,2,2)/AFULL(M) + C2
