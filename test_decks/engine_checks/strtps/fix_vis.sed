/^      IF(METRIC.EQ.2) WRITE(N6,3390)(TEMP(NM),NM=1,12),(VIS(NM),NM=1,12)/a\
      IF(METRIC.EQ.2) THEN\
C     Fix: convert cm2/s to ft2/s once, after the table is printed.\
                      DO 3395 NM = 1,12\
 3395                 VIS(NM) = VIS(NM)/929.03\
                      ENDIF
s|^      IF(METRIC.EQ.2) VIS(MONTH) = VIS(MONTH)/929.03|C     Fix: no longer divided again at every recomputation.|
