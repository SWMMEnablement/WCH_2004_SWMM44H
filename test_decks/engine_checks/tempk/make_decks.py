"""A made-up NWS TD-3200 year (station 080025, 1956): TMAX 80 F, TMIN 60 F, EVAP 10+month
hundredths of an inch per day, WDMV 120 miles per day; Temp decks for KTYPE 1, 5 and 6."""
import calendar
def rec(el, mon, v):
    s = "DLY" + "080025" + "02" + el + " F" + "1956" + f"{mon:02d}" + "9999031"
    nd = calendar.monthrange(1956, mon)[1]
    for d in range(1, 32):
        s += f"{d:02d}18{(v if d <= nd else -9999):6d}  "
    return s
L = []
for m in range(1, 13):
    L += [rec("TMAX", m, 80), rec("TMIN", m, 60), rec("EVAP", m, 10 + m), rec("WDMV", m, 120)]
open("NWS3200.DAT", "w").write("\n".join(L) + "\n")
for k in (1, 5, 6):
    open(f"K{k}.dat", "w").write(f"""SW    1      8       9
MM   7       1         2          3        10         11        12       13
@             8                       'NWS3200.DAT'
@             9                       'tk{k}.int'
$TEMP
A1 ' KTYPE {k} test'
A1 ' NWS 3200 file'
B1   0    80025    {k}    19560101 19561231   1 {"  0.7" * 12}
$ENDPROGRAM
""")
