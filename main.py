import json, os, math
from bisect import bisect_left, bisect_right


def M(a):
    s = sorted(a)
    n = len(s)
    return s[n // 2] if n % 2 else (s[n // 2 - 1] + s[n // 2]) / 2


def classify(t, v):
    n = len(t)
    y = [math.log10(x) for x in v]
    # ---- floor split ----
    sy = sorted(y)
    gaps = sorted(((sy[i + 1] - sy[i], i) for i in range(n - 1)), reverse=True)
    act = list(range(n))
    tried = 0
    for g, i in gaps:
        if g < 0.17 or tried >= 3:
            break
        tried += 1
        thr = sy[i]
        L = [j for j in range(n) if y[j] <= thr]
        U = [j for j in range(n) if y[j] > thr]
        if len(U) < 4:
            continue
        ut = [t[j] for j in U]
        surrounded = (sum(1 for j in L if t[j] < ut[0]) >= 3 and
                      sum(1 for j in L if t[j] > ut[-1]) >= 3)
        ok = False
        if len(L) <= 3:
            ok = True
        elif M([y[j] for j in U]) - M([y[j] for j in L]) >= 0.85 and not surrounded:
            ok = True
        else:
            for j in L:
                b = bisect_left(ut, t[j])
                a = len(ut) - bisect_right(ut, t[j])
                if b >= 3 and a >= 3:
                    ok = True
                    break
        if ok:
            act = U
            break
    ta = [t[j] for j in act]
    ya = [y[j] for j in act]
    # ---- rules A / B ----
    if len(ta) < 15 or ta[-1] - ta[0] < 14:
        return ("insufficient_data", None)
    # ---- glitches ----
    m = len(ta)
    gl = set()
    for i in range(1, m - 1):
        if (abs(ya[i] - ya[i - 1]) > 0.3 and abs(ya[i] - ya[i + 1]) > 0.3
                and abs(ya[i + 1] - ya[i - 1]) < 0.2):
            gl.add(i)
    if m >= 3:
        if abs(ya[0] - ya[1]) > 0.35 and abs(ya[0] - ya[2]) > 0.35 and abs(ya[1] - ya[2]) < 0.2:
            gl.add(0)
        if abs(ya[-1] - ya[-2]) > 0.35 and abs(ya[-1] - ya[-3]) > 0.35 and abs(ya[-2] - ya[-3]) < 0.2:
            gl.add(m - 1)
    tc = [ta[i] for i in range(m) if i not in gl]
    yc = [ya[i] for i in range(m) if i not in gl]
    n = len(tc)
    if n < 10:
        return ("no_change", None)
    # ---- noise / baseline ----
    d = [yc[i + 1] - yc[i] for i in range(n - 1)]
    md = M(d)
    sigma = 1.4826 * M([abs(x - md) for x in d]) / math.sqrt(2)
    theta = max(0.045, 1.7 * sigma)
    Dmin = max(0.06, 1.7 * sigma)
    span = tc[-1] - tc[0]
    w = min(max(12, 0.15 * span), 25)
    base = [yc[i] for i in range(n) if tc[i] <= tc[0] + w]
    m1 = M(base) if len(base) >= 4 else M(yc[:6])
    P5 = [M(yc[i:i + 5]) for i in range(n - 4)]

    def W(k):
        j = bisect_left(tc, tc[k] + 14, k)
        if j - k < 4:
            j = min(n, k + 4)
            while j > k and tc[j - 1] > tc[k] + 21:
                j -= 1
        seg = sorted(yc[k:j])
        if len(seg) > 48:
            seg = seg[::(len(seg) + 23) // 24]
        m = len(seg)
        med = seg[m // 2] if m % 2 else (seg[m // 2 - 1] + seg[m // 2]) / 2
        return med, seg[m // 4]

    def scan(kmin, tier2):
        k = max(6, kmin)
        while k < n and n - k >= 7 and tc[-1] - tc[k] >= 14:
            if tc[k - 1] - tc[0] >= 10:
                if tier2:
                    if k + 1 < len(P5) and P5[k] > m1 + theta and P5[k + 1] > m1 + theta:
                        return k
                else:
                    w0, w1 = W(k), W(k + 1)
                    if (w0[0] > m1 + theta and w1[0] > m1 + theta
                            and w0[1] > m1 + 0.3 * theta and w1[1] > m1 + 0.3 * theta):
                        return k
            k += 1
        return None

    def thirds(k):
        t0, t1 = tc[k], tc[-1]
        e1 = bisect_left(tc, t0 + (t1 - t0) / 3, k)
        e2 = bisect_left(tc, t0 + 2 * (t1 - t0) / 3, k)
        ps = []
        for a, b in ((k, e1), (e1, e2), (e2, n)):
            if b - a >= 1:
                seg = yc[a:b]
                if len(seg) > 200:
                    seg = seg[::(len(seg) + 99) // 100]
                ps.append(M(seg))
            else:
                ps.append(None)
        if any(p is None for p in ps):
            q = (n - k) // 3
            ps = [M(yc[k:k + q]), M(yc[k + q:k + 2 * q]), M(yc[k + 2 * q:])]
        return ps

    def rise_onset(k, p1, p3):
        t0, t1 = tc[k], tc[-1]
        bins = []
        for i in range(8):
            a = bisect_left(tc, t0 + i * (t1 - t0) / 8, k)
            b = bisect_left(tc, t0 + (i + 1) * (t1 - t0) / 8, k) if i < 7 else n
            if b > a:
                seg = yc[a:b]
                if len(seg) > 200:
                    seg = seg[::(len(seg) + 99) // 100]
                bins.append(((tc[a] + tc[b - 1]) / 2, M(seg)))
        base = m1
        early = [b for b in bins if b[1] <= m1 + 0.35 * (p3 - m1)]
        if len(bins) >= 2 and bins[0][1] > m1 + 0.5 * theta and bins[1][1] - bins[0][1] <= 0.03:
            base = bins[0][1]
            early = [b for b in bins if b[1] > base + 0.03][:4]
        if len(early) < 3:
            early = bins[:3]
            base = m1
        onset = (tc[k - 1] + tc[k]) / 2
        if len(early) >= 3:
            # least squares quadratic y = A + B x + C x^2, x = t - tc[k]
            xs = [b[0] - t0 for b in early]
            ys = [b[1] for b in early]
            s = [0.0] * 5
            for x in xs:
                p = 1.0
                for i in range(5):
                    s[i] += p
                    p *= x
            r = [sum(ys[i] * xs[i] ** j for i in range(len(xs))) for j in range(3)]
            A = [[s[0], s[1], s[2], r[0]], [s[1], s[2], s[3], r[1]], [s[2], s[3], s[4], r[2]]]
            ok = True
            for c in range(3):
                piv = max(range(c, 3), key=lambda rr: abs(A[rr][c]))
                if abs(A[piv][c]) < 1e-12:
                    ok = False
                    break
                A[c], A[piv] = A[piv], A[c]
                for rr in range(c + 1, 3):
                    f = A[rr][c] / A[c][c]
                    for cc in range(c, 4):
                        A[rr][cc] -= f * A[c][cc]
            if ok:
                sol = [0.0] * 3
                for c in (2, 1, 0):
                    sol[c] = (A[c][3] - sum(A[c][j] * sol[j] for j in range(c + 1, 3))) / A[c][c]
                a0, b0, c0 = sol
                cand = []
                if b0 > 0 and c0 * (t1 - t0) / b0 > -0.2:
                    disc = b0 * b0 - 4 * c0 * (a0 - base)
                    if abs(c0) < 1e-9:
                        cand = [(base - a0) / b0]
                    elif disc >= 0:
                        sq = math.sqrt(disc)
                        cand = [(-b0 - sq) / (2 * c0), (-b0 + sq) / (2 * c0)]
                    cand = [x for x in cand if -25 <= x <= xs[0] + 2]
                if cand:
                    onset = t0 + max(cand)
                else:
                    eps = max(0.035, 0.12 * (p3 - base))
                    slope = max((p3 - p1) / max(t1 - t0, 1), 1e-6)
                    j = max(0, k - 8)
                    while j < len(P5) and tc[j] <= t0 + 30:
                        if P5[j] > base + eps and j + 3 < len(P5) and P5[j + 3] > base + eps:
                            corr = min(5, max(0, (P5[j] - base - eps) / slope))
                            onset = tc[min(j + 2, n - 1)] - corr
                            break
                        j += 1
        return min(max(onset, tc[k] - 25, tc[0]), tc[k] + 30, tc[-1])

    def shape(k):
        peak = max(P5[k:])
        if peak < m1 + Dmin:
            return None
        p1, p2, p3 = thirds(k)
        idx = bisect_left(tc, tc[-1] - 10)
        pend = M(yc[min(idx, n - 5):])
        D = peak - m1
        if pend - m1 <= 0.45 * D and p3 < peak - 0.3 * D:
            Eall = [i for i in range(k, n) if yc[i] > m1 + 0.45 * D]
            clusters = []
            for i in Eall:
                if clusters and i - clusters[-1][-1] <= 3:
                    clusters[-1].append(i)
                else:
                    clusters.append([i])
            ip = k + P5[k:].index(peak)
            E = []
            extra = 0
            for c in clusters:
                if c[0] < ip + 5 and c[-1] >= ip:
                    E = c
                else:
                    extra += len(c)
            ver = False
            if len(E) >= 3 and tc[E[-1]] - tc[E[0]] >= 1.5 and D >= 0.10:
                rec = yc[E[-1] + 1:]
                if (len(rec) >= 3 and M(rec) <= m1 + 0.45 * D
                        and tc[E[-1]] - tc[E[0]] <= 0.7 * (tc[-1] - tc[k])
                        and len(E) / (E[-1] - E[0] + 1) >= 0.55
                        and extra <= max(5, 0.6 * len(E))):
                    ver = True
            if ver:
                h = len(E) // 2
                gap_before = E[0] > 0 and tc[E[0]] - tc[E[0] - 1] >= 3
                if (gap_before and tc[E[-1]] - tc[E[0]] <= 6 and yc[E[0]] >= peak - 0.2 * D
                        and M([yc[i] for i in E[:h]]) > M([yc[i] for i in E[h:]]) + 0.3 * D):
                    return ("rescan", E[-1] + 1)
                thr = m1 + 0.4 * D
                onset = (tc[k - 1] + tc[k]) / 2
                for j in range(max(1, k - 5), n - 2):
                    if yc[j] > thr and M(yc[j:j + 3]) > thr:
                        onset = (tc[j - 1] + tc[j]) / 2
                        break
                return ("spike_recovery", onset)
            if pend - m1 < Dmin:
                return None
        if pend - m1 >= Dmin:
            frac = sum(1 for i in range(k, n) if yc[i] > m1 + theta) / (n - k)
            half = sorted(yc[k + (n - k) // 2:])
            if frac < 0.65 or half[len(half) // 4] <= m1 + 0.4 * Dmin:
                return None
            if p3 - m1 >= Dmin and p3 - p1 >= 0.35 * (p3 - m1) and p3 - p2 >= 0.12 * (p3 - m1):
                return ("sustained_rise", rise_onset(k, p1, p3))
            onset = (tc[k - 1] + tc[k]) / 2
            for j in range(max(1, k - 5), n - 2):
                if yc[j] > m1 + 0.3 * (pend - m1) and M(yc[j:j + 5]) > m1 + 0.55 * (pend - m1):
                    onset = (tc[j - 1] + tc[j]) / 2
                    break
            return ("step_stable", onset)
        return None

    k0 = scan(6, False)
    if k0 is None:
        k0 = scan(6, True)
    if k0 is not None:
        m1 = M(yc[:k0])
    kmin = 6
    result = None
    for _ in range(4):
        k = scan(kmin, False)
        if k is None:
            k = scan(kmin, True)
        if k is None and kmin == 6:
            k = k0
        if k is None:
            break
        r = shape(k)
        if r is None:
            break
        if r[0] == "rescan":
            kmin = r[1]
            continue
        result = r
        break
    if result is not None:
        lab, onset = result
        return (lab, min(max(onset, t[0]), t[-1]))
    # ---- rule C / no_change ----
    s_found = None
    lo = max(0, n - 120)
    for s in range(n - 2, lo - 1, -1):
        seg = yc[s:]
        if M(seg) > m1 + Dmin and sum(1 for x in seg if x > m1 + theta) >= 0.8 * len(seg):
            s_found = s
    if s_found is None:
        return ("no_change", None)
    s = s_found
    seg = yc[s:]
    e = sum(1 for x in seg if x > m1 + theta)
    # fallback: a confirmable change the scan missed
    if s >= 6 and tc[s - 1] - tc[0] >= 10 and e >= 7 and tc[-1] - tc[s] >= 14:
        r = shape(s)
        if r is not None and r[0] != "rescan":
            return (r[0], min(max(r[1], t[0]), t[-1]))
        return ("no_change", None)
    # exclusions
    pre_peak = max(P5[:max(1, s - 4)]) if s >= 1 else m1
    if pre_peak >= M(seg) - theta:
        return ("no_change", None)
    if s > 0 and tc[s] - tc[s - 1] >= 3 and yc[-1] < yc[s] - 0.3 * (yc[s] - m1):
        return ("no_change", None)
    if 2 <= e <= 6:
        return ("insufficient_data", None)
    if e >= 7 and tc[-1] - tc[s] < 14:
        return ("insufficient_data", None)
    return ("no_change", None)


def main():
    idir = os.environ.get("MAKEFUN_INPUT_DIR", "/input")
    odir = os.environ.get("MAKEFUN_OUTPUT_DIR", "/output")
    os.makedirs(odir, exist_ok=True)
    for fn in sorted(os.listdir(idir)):
        if not fn.endswith(".in"):
            continue
        try:
            with open(os.path.join(idir, fn)) as f:
                data = json.load(f)
            lab, onset = classify(data["timestamps"], data["values"])
        except Exception:
            lab, onset = "no_change", None
        with open(os.path.join(odir, fn[:-3] + ".out"), "w") as f:
            f.write(json.dumps({"label": lab, "onset_time": onset}))


main()
