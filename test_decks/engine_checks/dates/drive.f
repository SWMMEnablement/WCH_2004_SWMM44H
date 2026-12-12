      PROGRAM DRIVE
      INCLUDE 'STIMER.INC'
      INTEGER Y,M,D,ML(12),KD0
      DATA ML/31,28,31,30,31,30,31,31,30,31,30,31/
C     every day 1890-2110: day of year (JDATE), days since year 1 (KDATE),
C     and DATED's month/day back from the Julian date
      DO 30 Y = 1890,2110
      DO 20 M = 1,12
      MD = ML(M)
      IF(M.EQ.2.AND.MOD(Y,4).EQ.0) MD = 29
      DO 10 D = 1,MD
      IY = Y
      J  = JDATE(D,M,IY)
      IY = Y
      K  = KDATE(D,M,IY)
      JULDAY = Y*1000 + J
      CALL DATED
      WRITE(*,'(3I5,2I9,2I4)') Y,M,D,J,K,MONTH,NDAY
   10 CONTINUE
   20 CONTINUE
   30 CONTINUE
      END
