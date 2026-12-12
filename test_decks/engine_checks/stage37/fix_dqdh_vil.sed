343i\
        IF(ISOL.LE.1.AND.QWEIR.GT.0.0.AND.HEADW.GT.0.0.AND.\
     +     Y1.LE.YTOP(I)+Z(J1)) THEN\
                    DQW = 1.5*QWEIR/HEADW\
                    IF(ISUBEQ(I).EQ.0.AND.Y2.GT.CREST.AND.Y1.GT.CREST) THEN\
                      R2 = (Y2-CREST)/(Y1-CREST)\
                      CW = 1.0\
                      SW = 0.0\
                      IF(R2.GT.0.30) CW = 1.0-0.1*(R2-0.3)/0.45\
                      IF(R2.GT.0.30) SW = 0.1/0.45\
                      IF(R2.GT.0.75) CW = 0.9-0.1*(R2-0.75)/0.1\
                      IF(R2.GT.0.75) SW = 1.0\
                      IF(R2.GT.0.85) CW = 0.8-0.4*(R2-0.85)/0.1\
                      IF(R2.GT.0.85) SW = 4.0\
                      IF(R2.GT.0.95) CW = 0.4-0.4*(R2-0.95)/0.05\
                      IF(R2.GT.0.95) SW = 8.0\
                      IF(CW.GT.0.0) DQW = DQW + QWEIR/CW*SW/(Y1-CREST)\
                      ENDIF\
                    IF(ISUBEQ(I).GE.1.AND.Y2.GT.CREST.AND.Y1.GT.CREST) THEN\
                      R2 = AMIN1((Y2-CREST)/(Y1-CREST),0.9999)\
                      EN = 1.5\
                      IF((KW.EQ.3.OR.KW.EQ.4).AND.DIR.GT.0.0) EN = 1.66667\
                      IF(KW.EQ.5.OR.KW.EQ.6) EN = 2.5\
                      CW = (1.0-R2**EN)**0.385\
                      IF(CW.GT.0.0) DQW = 1.5*QWEIR/CW/HEADW\
                      ENDIF\
                    SUMAL(J1) = SUMAL(J1) + DQW\
                    IF(J2.GT.0) SUMAL(J2) = SUMAL(J2) + DQW\
                    ENDIF
