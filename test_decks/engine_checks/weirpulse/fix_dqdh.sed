343i\
        IF(ISOL.LE.1.AND.QWEIR.GT.0.0.AND.HEADW.GT.0.0.AND.\
     +     Y1.LE.YTOP(I)+Z(J1)) THEN\
                    SUMAL(J1) = SUMAL(J1) + 1.5*QWEIR/HEADW\
                    IF(J2.GT.0) SUMAL(J2) = SUMAL(J2) + 1.5*QWEIR/HEADW\
                    ENDIF
