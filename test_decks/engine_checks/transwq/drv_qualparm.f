      PROGRAM DRVQP
C     Finding 64 harness: QUALPARM for one rectangular conduit (type 2, 4 ft wide, 3 ft deep,
C     1,000 ft), water 1 ft deep at both ends and both time levels (A = 4 ft2). Called three
C     times, as QUALSOLN does at each step; expected settling depth DBARSETL = A/width = 1 ft.
      INCLUDE 'TAPES.INC'
      INCLUDE 'TABLES.INC'
      INCLUDE 'HUGO.INC'
      INCLUDE 'NEW81.INC'
      INCLUDE 'TST.INC'
      INCLUDE 'TRANWQ.INC'
      EXTERNAL TRBLK
      READ(*,*) YD,WD
      M = 1
      NTYPE(1) = 2
      GEOM1(1) = 3.0
      GEOM2(1) = WD
      AFULL(1) = 3.0*WD
      DIST(1)  = 1000.0
      NWQ = 1
      TWATER(1) = 20.0
      DO 5 I = 1,2
      DO 5 J = 1,2
    5 A(1,I,J) = YD*WD
      DO 10 K = 1,3
      CALL QUALPARM(AS,ASSETL,DBAR,DBARSETL,VELL,CS,WAVG)
   10 WRITE(*,'(I3,1P,4E14.6)') K,DBARSETL,ASSETL,DBAR,WAVG
      END
