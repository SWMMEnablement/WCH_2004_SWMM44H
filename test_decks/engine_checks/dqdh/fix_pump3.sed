/^                       QOUT = 0.5\*(QO(LINK) + QOUT)$/a\
        IF(ISOL.LE.1) THEN\
                DQP = 0.5*(PRINTP3(IPUMP,DH-0.05)-PRINTP3(IPUMP,DH+0.05))/0.1\
                IF(DQP.GT.0.0) THEN\
                        SUMAL(J1) = SUMAL(J1) + DQP\
                        SUMAL(J2) = SUMAL(J2) + DQP\
                        ENDIF\
                ENDIF
