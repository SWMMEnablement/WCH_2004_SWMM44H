"""Read the flow records (JDAY, TMDAY, DELT, Q...) of a one-location interface file."""
import struct, sys
def recs(fn, nloc=1):
    b = open(fn, "rb").read(); i = 0; out = []
    while i + 4 <= len(b):
        n = struct.unpack_from("<i", b, i)[0]
        if n < 0 or i + 8 + n > len(b): break
        p = b[i+4:i+4+n]
        if n == 12 + 4*nloc:
            j, t, dt = struct.unpack_from("<iff", p); q = struct.unpack_from("<%df" % nloc, p, 12)
            if 1900000 < j < 2100000 or j == 9999999: out.append((j, t, dt) + q)
        i += n + 8
    return out
if __name__ == "__main__":
    r = recs(sys.argv[1])
    days = sorted(set(x[0] for x in r))
    print(sys.argv[1], "records", len(r), "dates", days[:6], "..." if len(days) > 6 else "", "last", r[-1][:3])
    vol = sum(x[2]*x[3] for x in r); print("  volume sum(DELT*Q) %.4g" % vol)
