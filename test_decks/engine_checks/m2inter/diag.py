import sys, collections
rows = [l.split() for l in open(sys.argv[1]) if l.strip()]
by = collections.defaultdict(list)
for n, yu, cu, yt, ct in rows:
    by[n].append((float(yu), float(cu), float(yt), float(ct)))
for n in sorted(by):
    r = by[n]
    zero = sum(1 for a in r if a[0] == 0 and a[1] == 0)
    wrong = sum(1 for a in r if abs(a[0] - a[2]) > 1e-3 or abs(a[1] - a[3]) > 1e-3)
    mild_used = sum(1 for a in r if a[0] > a[1]); mild_true = sum(1 for a in r if a[2] > a[3])
    mid = r[len(r) // 2]
    print(f"  {n}: calls {len(r)}, stale {wrong} ({zero} with both zero), M2 used {mild_used} vs true {mild_true}; "
          f"mid call used {mid[0]:.3f}/{mid[1]:.3f} true {mid[2]:.3f}/{mid[3]:.3f}")
