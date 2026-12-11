/SUBROUTINE DEPTHX25/,/^      END/{
s/^                     WIDTH = BRAREA(M,I)$/                     WIDTH = AMAX1(BRTW(M,I),1.0E-6)/
s/YC    = DELTD\*(FLOAT(I-2)+DELTA)\*DEEP(N)/YC    = (FLOAT(I-2)+DELTA)*DEEP(N)\/DELTD/
s/YNORM = DELTD\*(FLOAT(I-2)+DELTA)\*DEEP(N)/YNORM = (FLOAT(I-2)+DELTA)*DEEP(N)\/DELTD/
}
