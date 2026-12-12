s/^      tiddate(2) = tjulday + thour\/24.0/      tiddate(2) = DBLE(ityear*1000+JDATE(itday,itmonth,ityear)) + DBLE(thour)\/24.0D0/
s/^      tiddate(2) = tjulday + thour$/      tiddate(2) = DBLE(ityear*1000+JDATE(itday,itmonth,ityear)) + DBLE(thour)/
