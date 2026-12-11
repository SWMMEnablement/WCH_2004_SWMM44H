s/^      tiddate(2) = tjulday + thour\/24.0/      tiddate(2) = DBLE(ityear*1000+JDATE(itday,itmonth,ityear)) + DBLE(thour)\/24.0D0/
s/^      tiddate(2) = tjulday + thour$/      tiddate(2) = DBLE(ityear*1000+JDATE(itday,itmonth,ityear)) + DBLE(thour)/
s/^      TIMENOW = JULDAY+TIMDAY\/24.0\/60.0\/60.0/      TIMENOW = DBLE(JULDAY) + DBLE(TIMDAY)\/86400.0D0/
