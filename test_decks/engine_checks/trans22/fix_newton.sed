/^      IF(ABS(D).LE.EPSIL) THEN$/a\
                          ATRY = ALPHA - D\
                          IF(ATRY.GE.0.0.AND.ATRY.LE.1.0) THEN\
                             ALPHA = ATRY\
                             PS    = PSI(ALPHA)\
                             RETURN\
                             ENDIF
