s/^\t     WIND  = WIND\/CMET(1,2)$/C\t     WIND  = WIND\/CMET(1,2)/
s/^\t     WIND(N)   = WINDDEF$/\t     WIND(N)   = WINDDEF\n\t     IF(METRIC.EQ.2) WIND(N) = WINDDEF*CMET(1,2)/
s/^\t      WIND(K)   = VR(5)\/CMET(1,2)$/\t      WIND(K)   = VR(5)/
s/^\t   IF(METRIC.EQ.2) SOD(K) = VR(6)\/86400.\/CMET(13,2)\*1000.$/\t   IF(METRIC.EQ.2) SOD(K) = VR(6)\/86400.\/CMET(13,2)*1000.\n\t   IF(METRIC.EQ.2) WIND(K) = VR(5)*CMET(1,2)/
