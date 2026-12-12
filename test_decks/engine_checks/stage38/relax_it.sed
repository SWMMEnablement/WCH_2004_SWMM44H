/^                QP(LINK) = DIR\*QWEIR$/c\
                IF(IT.GT.0) THEN\
                   QNEWW = 0.5*DIR*QWEIR + 0.5*QP(LINK)\
                   IF(QNEWW*QP(LINK).LT.0.0) QNEWW = SIGN(0.001,QNEWW)\
                   QP(LINK) = QNEWW\
                   ELSE\
                   QP(LINK) = DIR*QWEIR\
                   ENDIF
