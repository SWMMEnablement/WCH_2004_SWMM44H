      PROGRAM DRVK2
C     Reaeration (REAERATE) for a slow, deep reach (10 ft, 0.05 ft/s, 20 C) at a given wind speed
C     in ft/s: flow-driven K2, wind-driven K2, and the K2 used (the larger), all in 1/day.
      DIMENSION REA(3)
      READ(*,*) WIND
      DBAR = 10.0
      VELL = 0.05
      TAIR = 20.0
      TWATER = 20.0
      THETA3 = 1.024
      KWIND = 0
      KOVAR = 0
      XLAMBDA = 3.0
      ZEE = 0.25
      CAPPA = 0.4
      GAMMAZ = 6.5
      UTSTAR = 11.0
      PRESURE = 1000.0
      UCSTAR = 10.0
      CAPPA3 = 0.4**0.3333333
      SALINITY = 0.0
      ZAA = 1000.0
      N6 = 6
      CALL REAERATE(DECAY2,DBAR,VELL,WIND,TAIR,TWATER,REA,
     1 THETA3,KWIND,KOVAR,GNUW,GNUA,RHOW,RHOA,DMOLEC,XLAMBDA,ZEE,CAPPA,
     2 GAMMAZ,UTSTAR,PRESURE,UCSTAR,CAPPA3,CDRAG,I,DELG1,ZZERO,USTAR,
     3 CAYEL,DECAY2W,SALINITY,G1,ZAA,N6,DECAY2F)
      WRITE(*,'(F8.3,1P,3E12.4)') WIND,DECAY2F*86400.,DECAY2W*86400.,
     1 DECAY2*86400.
      END
