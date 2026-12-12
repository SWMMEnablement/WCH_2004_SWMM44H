"""Find FORMAT statements where a scale factor kP (k != 0) is still in force at a later F descriptor.
Fortran keeps a scale factor for the rest of the format: after 1PE14.4, an F14.2 prints its value
times 10. Usage: python3 scan.py <WCH_2004 folder>  -> one line per affected FORMAT."""
import os, re, sys, glob
src = sys.argv[1]
def statements(path):
    lines = open(path, errors="ignore").read().replace("\r", "").split("\n")
    out, cur, start = [], None, 0
    for i, l in enumerate(lines, 1):
        if not l or l[0] in "Cc*!":
            continue
        if l.startswith("\t"):
            cont = len(l) > 1 and l[1] in "123456789"
            body = l[2:] if cont else l[1:]
        else:
            cont = len(l) > 5 and l[5] not in " 0"
            body = l[6:] if len(l) > 6 else ""
        lab = l[:5].strip() if not l.startswith("\t") else ""
        if cont and cur is not None:
            cur[2] += body
        else:
            if cur: out.append(cur)
            cur = [i, lab, body]
    if cur: out.append(cur)
    return out
def tokens(fmt):
    """Descriptors outside quotes and Hollerith, as a flat list (repeat groups not expanded)."""
    s, i, out = fmt, 0, []
    while i < len(s):
        c = s[i]
        if c in "'\"":
            j = s.index(c, i + 1) if c in s[i + 1:] else len(s)
            while j + 1 < len(s) and s[j + 1] == c:
                j = s.index(c, j + 2)
            i = j + 1; continue
        m = re.match(r"(\d+)H", s[i:], re.I)
        if m and (i == 0 or not s[i - 1].isalnum() and s[i - 1] != "."):
            i += len(m.group(0)) + int(m.group(1)); continue
        m = re.match(r"(-?\d+)P", s[i:], re.I)
        if m:
            out.append(("P", int(m.group(1)))); i += len(m.group(0)); continue
        m = re.match(r"\d*F\d+\.\d+", s[i:], re.I)
        if m:
            out.append(("F", m.group(0))); i += len(m.group(0)); continue
        i += 1
    return out
for path in sorted(glob.glob(os.path.join(src, "*.FOR")) + glob.glob(os.path.join(src, "*.for"))):
    for line, lab, body in statements(path):
        m = re.match(r"\s*FORMAT\s*\((.*)\)\s*$", body, re.I | re.S)
        if not m: continue
        p, hit = 0, []
        for k, v in tokens(m.group(1)):
            if k == "P": p = v
            elif p != 0: hit.append(f"{v} at {p}P")
        if hit:
            print(f"{os.path.basename(path)}:{line} FORMAT {lab}: " + ", ".join(hit))
