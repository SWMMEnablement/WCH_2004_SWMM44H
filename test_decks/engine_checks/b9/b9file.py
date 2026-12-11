"""Summarize a B9 file (ASCII or binary): records, volume (sum DT*Q), first two dated records."""
import struct, sys
p = sys.argv[1]; b = open(p, 'rb').read()
if b[:4] == struct.pack('<i', 80):
    rows, i = [], 0
    while i < len(b):
        n = struct.unpack_from('<i', b, i)[0]
        if n == 16: rows.append(struct.unpack_from('<iff f', b, i + 4))
        i += n + 8
    first = ["%d %.0f s" % (r[0], r[1]) for r in rows[:2]]
    vol = sum(r[2] * r[3] for r in rows)
else:
    rows = [l.split() for l in b.decode().splitlines() if len(l.split()) >= 6 and l.split()[0].isdigit()]
    first = ["%s/%s/%s %s h" % (r[0], r[1], r[2], r[3]) for r in rows[:2]]
    vol = sum(float(r[4]) * float(r[5]) for r in rows)
print("%d records, volume %.0f ft3, first %s" % (len(rows), vol, "; ".join(first)))
