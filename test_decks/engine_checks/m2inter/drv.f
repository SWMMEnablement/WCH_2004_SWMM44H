      PROGRAM DRV
C     Columns of RS2INTER at DNRATIO = 1 (what NHEAD's call gives)
C     and at the real downstream depth, for a 3 ft circular pipe.
      REAL YNL,YNH,YN,YC,F1,F2
      YN = 0.8
      YC = 1.6
      WRITE(*,'(A)') ' YNL   YNH   asCalled  withYNH'
      DO I = 0,4
      DO K = 0,4
      YNL = YN + (YC-YN)*FLOAT(I)/4.0
      YNH = YN + (YC-YN)*FLOAT(K)/4.0
      F1 = RS2INTER(YNL,YC,YN,YC,1,3.0)
      F2 = RS2INTER(YNL,YNH,YN,YC,1,3.0)
      WRITE(*,'(2F6.2,2F10.3)') YNL,YNH,F1,F2
      ENDDO
      ENDDO
      END
