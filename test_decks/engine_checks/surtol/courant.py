# for each deck: largest minutes any conduit ran with DELT above its Courant step (stock output)
import sys, re, os
R = sys.argv[1]; tag = sys.argv[2]
out = {}
for f in os.listdir(R):
    if not (f.startswith(tag + ".") and f.endswith(".txt")): continue
    t = open(os.path.join(R, f), errors="replace").read(); n = f[len(tag) + 1:-4]
    i = t.find("TIME IN MINUTES DELT > COURANT TIME STEP")
    if i < 0: out[n] = 0.0; continue
    seg = t[i:i + 20000]; j = seg.find("---------"); seg = seg[j:]; k = seg.find("\n\n"); seg = seg[:k if k > 0 else 4000]
    vals = [float(x) for x in re.findall(r"\s(\d+\.\d\d)(?=\s|$)", seg)]
    out[n] = max(vals) if vals else 0.0
for n in sorted(out): print(n, out[n])
