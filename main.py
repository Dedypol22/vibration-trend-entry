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
        elif sum(1 for x in ut if x < t[L[len(L) // 2]]) >= 0.15 * len(U):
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
        def hit(k):
            if tc[k - 1] - tc[0] < 10:
                return False
            if tier2:
                return k + 1 < len(P5) and P5[k] > m1 + theta and P5[k + 1] > m1 + theta
            w0, w1 = W(k), W(k + 1)
            return (w0[0] > m1 + theta and w1[0] > m1 + theta
                    and w0[1] > m1 + 0.3 * theta and w1[1] > m1 + 0.3 * theta)

        k = max(6, kmin)
        step = max(1, n // 4000)
        while k < n and n - k >= 7 and tc[-1] - tc[k] >= 14:
            if hit(k):
                for kk in range(max(6, k - step + 1, kmin), k):
                    if hit(kk):
                        return kk
                return k
            k += step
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
        # grid-search onset for through-origin quadratic on bin medians;
        # crossing estimator for concave (slowing) shapes
        def crossing(base, eps, j0):
            j = j0
            while j + 3 < len(P5) and tc[j] <= tc[k] + 25:
                if P5[j] > base + eps and P5[j + 3] > base + eps:
                    return j
                j += 1
            return k

        eps = max(0.04, 0.12 * (p3 - m1), 1.4 * sigma)
        jd = crossing(m1, eps, max(0, k - 6))
        bases = [m1]
        if k >= 8:
            srt = sorted(yc[:k])
            tr = srt[k // 10:k - k // 10]
            mb = sum(tr) / len(tr)
        else:
            mb = m1
        if abs(mb - m1) > 0.015:
            bases.append(mb)
        pl_added = False
        pl = W(k)[0]
        if pl > m1 + theta:
            jd2 = len(P5) - 1
            for j in range(k, len(P5)):
                if P5[j] > pl + 0.05:
                    jd2 = j
                    break
            run = []
            gap = 0
            i = min(jd2 + 2, n - 1)
            while i >= 0:
                if abs(yc[i] - pl) <= 0.05:
                    run.append(i)
                    gap = 0
                else:
                    gap += 1
                    if gap > 1:
                        break
                i -= 1
            if len(run) >= 4 and tc[run[0]] - tc[run[-1]] >= 6:
                seg_t = [tc[i] for i in run]
                seg_y = [yc[i] for i in run]
                mt = sum(seg_t) / len(seg_t)
                my = sum(seg_y) / len(seg_y)
                den = sum((t - mt) ** 2 for t in seg_t)
                slope_pl = sum((t - mt) * (y - my) for t, y in zip(seg_t, seg_y)) / den if den > 0 else 0.0
                j3 = min(jd2 + 6, len(P5) - 1)
                post_slope = (P5[j3] - P5[jd2]) / max(tc[min(j3 + 2, n - 1)] - tc[min(jd2 + 2, n - 1)], 1.0)
                if slope_pl <= 0.002 and post_slope > 0 and slope_pl <= 0.15 * post_slope:
                    bases.append(pl)
                    pl_added = True
        lo = max(tc[0], tc[k] - 35)
        bins = []
        for wb in (6.0, 12.0) if tc[-1] - lo >= 70 else (max(3.5, (tc[-1] - lo) / 8),):
            x = lo
            while x < tc[-1]:
                a = bisect_left(tc, x)
                b = bisect_left(tc, x + wb)
                if b > a:
                    seg = yc[a:b]
                    if len(seg) > 60:
                        seg = seg[::(len(seg) + 29) // 30]
                    bins.append((sum(seg) / len(seg), min(b - a, 10) / 2, x, x + wb))
                x += wb

        def fit(base, o, constr=True):
            s = 0.0
            pre_s = 0.0
            pre_w = 0.0
            S = [0.0] * 5
            R = [0.0] * 2
            post = []
            pw = 12 if (pl_added and base == pl) else 25
            for y, w, bs, e in bins:
                if e <= o:
                    if e > o - pw:
                        pre_s += w * (y - base) ** 2
                        pre_w += w
                else:
                    L = e - bs
                    u1 = max(0.0, bs - o)
                    u2 = e - o
                    A1 = (u2 * u2 - u1 * u1) / (2 * L)
                    A2 = (u2 ** 3 - u1 ** 3) / (3 * L)
                    wd = w / (1.0 + (u1 + u2) / 36.0) ** 2
                    post.append((A1, A2, y, wd))
                    d = y - base
                    S[2] += wd * A1 * A1
                    S[3] += wd * A1 * A2
                    S[4] += wd * A2 * A2
                    R[0] += wd * A1 * d
                    R[1] += wd * A2 * d
            if len(post) < 3:
                return 1e18, 0.0, 0.0
            det = S[2] * S[4] - S[3] * S[3]
            if abs(det) < 1e-12:
                return 1e18, 0.0, 0.0
            a = (R[0] * S[4] - R[1] * S[3]) / det
            b = (S[2] * R[1] - S[3] * R[0]) / det
            if constr and a < 0:
                a = 0.0
                b = max(0.0, R[1] / S[4]) if S[4] > 0 else 0.0
            for A1, A2, y, wd in post:
                s += wd * (y - base - a * A1 - b * A2) ** 2
            if pre_w > 0:
                s += 10 * pre_s / pre_w
            return s, b, a

        best = (1e18, (tc[k - 1] + tc[k]) / 2, 0.0, m1)
        olo = max(tc[3], tc[k] - 30)
        ohi = min(tc[-1] - 10, max(tc[k] + 10, tc[jd] + 15))
        for base in bases:
            o = olo
            while o <= ohi:
                v, b, a = fit(base, o)
                if v < best[0]:
                    best = (v, o, b, base)
                o += 0.5
        o = best[1]
        for base in bases:
            for do in (-0.25, 0.25):
                v, b, a = fit(base, o + do)
                if v < best[0]:
                    best = (v, o + do, b, base)
        if pl_added and best[3] != pl:
            bp = (1e18, best[1], 0.0, pl)
            o = olo
            while o <= ohi:
                v, b, a = fit(pl, o)
                if v < bp[0]:
                    bp = (v, o, b, pl)
                o += 0.5
            if bp[0] <= 1.3 * best[0]:
                best = bp
        onset = best[1]
        if best[3] != pl and not pl_added and -5 <= tc[jd] - best[1] <= 15:
            ofit = max(olo, tc[jd] - 2)
            _, b2, a2 = fit(best[3], ofit, constr=False)
            if b2 < 0:
                # concave: crossing estimator with fit slope at crossing
                tm = tc[min(jd + 2, n - 1)]
                slope = a2 + 2 * b2 * max(tm - ofit, 0)
                if slope > 0.002:
                    onset = tm - min(10, max(0.02, m1 + eps - best[3]) / slope)
        return min(max(onset, tc[0]), tc[-1])

    def shape(k):
        peak = max(P5[k:])
        if peak < m1 + Dmin:
            return None
        p1, p2, p3 = thirds(k)
        idx = bisect_left(tc, tc[-1] - 10)
        pend = M(yc[min(idx, n - 5):])
        peak3 = max(M(yc[i:i + 3]) for i in range(k, n - 2)) if n - k >= 3 else peak
        D = max(peak, peak3) - m1
        if pend - m1 <= 0.5 * D and p3 < peak - 0.3 * D:
            Eall = [i for i in range(k, n) if yc[i] > m1 + 0.5 * D]
            clusters = []
            for i in Eall:
                if clusters and i - clusters[-1][-1] <= 3 and tc[i] - tc[clusters[-1][-1]] <= 4:
                    clusters[-1].append(i)
                else:
                    clusters.append([i])
            ip = k + P5[k:].index(peak)
            E = []
            extra = 0
            regime = False
            for c in clusters:
                if c[0] < ip + 5 and c[-1] >= ip:
                    E = c
                else:
                    extra += len(c)
                    if (len(c) >= 2 and tc[c[-1]] - tc[c[0]] >= 0.8
                            and len(c) / (c[-1] - c[0] + 1) >= 0.7
                            and M([yc[i] for i in c]) >= m1 + 0.6 * D):
                        regime = True
            ver = False
            if len(E) >= 3 and tc[E[-1]] - tc[E[0]] >= 1.0 and D >= 0.12 and not regime:
                rec = yc[E[-1] + 1:]
                if (len(rec) >= 3 and M(rec) <= m1 + 0.5 * D
                        and tc[E[-1]] - tc[E[0]] <= 0.7 * (tc[-1] - tc[k])
                        and len(E) / (E[-1] - E[0] + 1) >= 0.55):
                    ver = True
            if ver:
                h = len(E) // 2
                gap_before = E[0] > 0 and tc[E[0]] - tc[E[0] - 1] >= 3
                emax = max(yc[i] for i in E)
                ehalf = [i for i in E if yc[i] > m1 + 0.5 * (emax - m1)]
                if (gap_before and tc[ehalf[-1]] - tc[ehalf[0]] <= 1.8
                        and yc[E[0]] >= emax - 0.15 * (emax - m1)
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
            t90 = next((tc[i] for i in range(k, len(P5)) if P5[i] >= m1 + 0.9 * (p3 - m1)), tc[-1])
            if (p3 - m1 >= Dmin and p3 - p1 >= 0.35 * (p3 - m1)
                    and (p3 - p2 >= 0.12 * (p3 - m1)
                         or (t90 - tc[k] >= 15 and pend > p2 + 0.08 * (p3 - m1)))):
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
    # exclusions (fe = first elevated reading of the suffix)
    fe = s + next(i for i, x in enumerate(seg) if x > m1 + theta)
    pre_peak = max(P5[:max(1, fe - 4)]) if fe >= 1 else m1
    if pre_peak >= M(seg) - theta:
        return ("no_change", None)
    if fe > 0 and tc[fe] - tc[fe - 1] >= 3 and yc[-1] < yc[fe] - 0.3 * (yc[fe] - m1):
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
