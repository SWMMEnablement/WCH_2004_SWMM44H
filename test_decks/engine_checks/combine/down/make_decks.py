"""Finding 56 downstream: Transport reading Combine's output (location 5) and each Runoff file
alone (location 100), through one manhole and a 6-ft pipe, 300-s steps for 72 h."""
def deck(intf, loc):
    return "\n".join([f"SW  1  8  9", "MM  3  10 11 12", f"@   8 '../runs/{intf}.INT'", f"@   9 'T_{intf}.int'",
        "$TRANSPORT", f"A1  'Transport reading {intf}.INT'", "A1  'finding 56 downstream'",
        "B1  864   0     0    2    1     1      0     4     000000   0      0",
        "B2  300.0   0.0001   0.0     0.0    0.0   00.0", "B3   0      0       0       0", "C1    0      0",
        f"E1 {loc}   0    0      0       19    0      0     0     0     0     0     0",
        f"E1 10  {loc}   0      0       1    1000.0  6.0   0.2   0.013  0  1  0",
        "E1 20  10   0      0       19    0      0     0     0     0     0     0",
        "H1  20", f"J2  {loc} 20", "$ENDPROGRAM"]) + "\n"
for f, loc in (("AG1", 5), ("GA1", 5), ("AB1", 5), ("A", 100), ("G", 100), ("B", 100)):
    open(f"D_{f}.dat", "w").write(deck(f, loc))
