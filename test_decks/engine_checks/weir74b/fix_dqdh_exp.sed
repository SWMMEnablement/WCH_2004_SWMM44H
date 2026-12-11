343i\
        IF(ISOL.LE.1.AND.QWEIR.GT.0.0.AND.HEADW.GT.0.0.AND.\
     +     Y1.LE.YTOP(I)+Z(J1)) THEN\
                    EW = 1.5\
                    IF(KW.EQ.3.OR.KW.EQ.4) EW = 1.66667\
                    IF(KW.EQ.5.OR.KW.EQ.6) EW = 2.5\
                    SUMAL(J1) = SUMAL(J1) + EW*QWEIR/HEADW\
                    IF(J2.GT.0) SUMAL(J2) = SUMAL(J2) + EW*QWEIR/HEADW\
                    ENDIF
