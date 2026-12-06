"""Slide 12: resource saving on the ViCell BLU qualification (memo 26-0084).
Five tests where a reduced design (both operators kept, n <= 16 per technology, >= 80% power)
reproduces the full-study verdict in every possible pick, with the confidence metrics alongside."""
from cartoon import *

W, H = 1120, 540
BLU_C, XR_C = ORANGE, TEAL
# label, attribute, n_full (XR,Blu), n_new (XR,Blu), design, verdict, picks, power_full, power_new,
# iECR full/new, maxGZR full/new, maxPR full/new
EX = [
    ("VCD  P3-P5 Day 3  Inoc expansion", "VCD", (36, 24), (12, 8), "all instruments, 1 of 3 samples per unit",
     "Equivalent", 3, 1.00, 0.99, (0.839, 0.944), (0.000, 0.117), (0.856, 0.137)),
    ("VCD  P6 Day 3  Inoc expansion", "VCD", (18, 12), (12, 6), "2 of 3 XR, 1 of 2 Blu instruments, all samples",
     "Equivalent", 6, 1.00, 0.98, (0.933, 0.920), (0.009, 0.273), (0.323, 0.035)),
    ("VCD  P10 Day 6  Production", "VCD", (18, 12), (6, 12), "1 of 3 XR instruments, both Blu, all samples",
     "Equivalent", 3, 1.00, 0.90, (0.952, 0.924), (0.024, 0.208), (0.188, 0.027)),
    ("Viability  P3-P6 Day 3  Inoc expansion", "Viab", (54, 36), (12, 8), "3 of 4 passages, all instruments, 1 of 3 samples",
     "Equivalent", 12, 1.00, 0.99, (0.802, 0.949), (0.000, 0.067), (0.966, 0.187)),
    ("Viability  P8 Day 4  n-2", "Viab", (18, 12), (8, 8), "2 of 3 XR instruments, both Blu, 2 of 3 samples",
     "Not equivalent", 9, 1.00, 0.92, (0.948, 0.916), (0.017, 0.246), (0.223, 0.032)),
]
NOTE = ["oversampling bred paradox (max PR 0.86); the cut removes it",
        "iECR cost 0.013; grey-zone risk rises but stays below 0.3",
        "iECR cost 0.028; TOST power still 0.90",
        "oversampling bred paradox (max PR 0.97); the cut removes it",
        "the failure is just as visible with 16 measurements"]
TOT_FULL = sum(sum(e[2]) for e in EX); TOT_NEW = sum(sum(e[3]) for e in EX)

TX, TW = 20, 600
TY = H - 84
ROW_H = 48
COLX = [TX + 6, TX + 336, TX + 428, TX + 516]   # test, original, reduced, saved
CHK_X = TX + TW - 4
RX0, RW = 652, 448                              # right panel


def dots(ax, x0, y0, n_full, n_new, color, keep_frac, label):
    per = 18; sp = 21; r = 7.5
    keep = set(np.round(np.linspace(0, n_full - 1, n_new)).astype(int)) if n_new < n_full else set(range(n_full))
    rows = int(np.ceil(n_full / per))
    for i in range(n_full):
        rr, cc = divmod(i, per)
        cx, cy = x0 + cc * sp, y0 - rr * sp
        if i in keep:
            ax.add_patch(Circle((cx, cy), r, fc=color, ec="white", lw=1, zorder=4))
        else:
            ax.add_patch(Circle((cx, cy), r, fc=color, ec="white", lw=1, zorder=4, alpha=1 - 0.85 * keep_frac))
            if keep_frac > 0.5:
                cross(ax, cx, cy, s=7, color=DGRAY, lw=1.5, z=6)
    text(ax, x0 - 12, y0 - (rows - 1) * sp / 2, label, 10, color, "bold", ha="right")
    return rows


def chip(ax, x, y, w, label, full, new, good, fmt="{:.3f}"):
    rbox(ax, x, y, w, 52, PAPER, ec=LGRAY, lw=1, r=7, z=2)
    text(ax, x + w / 2, y + 40, label, 9.5, GRAY, "bold")
    text(ax, x + w / 2, y + 17, f"{fmt.format(full)} → {fmt.format(new)}", 9.5, GREEN if good else ORANGE, "bold")


def frame(step, sub):
    """step: None = intro, 0..4 = example index, 'end' = totals. sub: 0 all dots, 1 thinned, 2 verdict + metrics."""
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "Same verdict, fewer measurements: ViCell BLU qualification", 17, DGRAY, "bold", ha="left")
    text(ax, 20, H - 47, "Reduced designs keep both operators, use ≤ 16 measurements per instrument type and keep ≥ 80% TOST power;", 9.5, GRAY, ha="left")
    text(ax, 20, H - 62, "every possible pick of the reduced design reproduces the verdict of the full study (5 of the 17 tests in memo 26-0084).", 9.5, GRAY, ha="left")
    # ---- table
    hy = TY
    for cx, h in zip(COLX, ["Test  /  reduced design", "Original n", "Reduced n", "Saved"]):
        text(ax, cx, hy, h, 10, DGRAY, "bold", ha="left")
    ax.plot([TX, TX + TW], [hy - 11, hy - 11], color=DGRAY, lw=1)
    for i, e in enumerate(EX):
        y = hy - 14 - (i + 1) * ROW_H + ROW_H / 2 + 8
        lit = step == i
        done = (isinstance(step, int) and i < step) or step == "end"
        if lit:
            rbox(ax, TX, y - ROW_H / 2 - 4, TW, ROW_H, "#F8E6F7", ec=MAG, lw=2, r=6, z=1)
        col = DGRAY if (lit or done) else GRAY
        text(ax, COLX[0], y + 8, e[0], 10, col, "bold" if lit else "normal", ha="left")
        text(ax, COLX[0], y - 9, e[4], 8.5, DGRAY if lit else GRAY, ha="left")
        nf, nn = e[2], e[3]
        text(ax, COLX[1], y + 8, f"{nf[0]} / {nf[1]}", 10, col, ha="left")
        text(ax, COLX[1], y - 9, f"XR / Blu = {sum(nf)}", 8, GRAY, ha="left")
        if (lit and sub >= 1) or done:
            text(ax, COLX[2], y + 8, f"{nn[0]} / {nn[1]}", 10, MAG, "bold", ha="left")
            text(ax, COLX[2], y - 9, f"= {sum(nn)}", 8, GRAY, ha="left")
            text(ax, COLX[3], y, f"−{1 - sum(nn) / sum(nf):.0%}", 12, GREEN, "bold", ha="left")
        if done or (lit and sub >= 2):
            check(ax, CHK_X, y, s=12, color=GREEN, lw=3)
    yb = hy - 14 - (len(EX) + 1) * ROW_H + 14
    if step == "end":
        rbox(ax, TX, yb - 28, TW, 44, PAPER, ec=MAG, lw=1.5, r=6, z=2)
        text(ax, TX + TW / 2, yb - 6, f"Total  {TOT_FULL} → {TOT_NEW} measurements  (−{1 - TOT_NEW / TOT_FULL:.0%})   •   all five verdicts unchanged", 10, MAG, "bold")
    # ---- right panel
    px, py = RX0 + 8, H - 92
    cxm = RX0 + RW / 2
    rbox(ax, RX0, 18, RW, H - 100, "white", ec=LGRAY, lw=1.2, r=10, z=0)
    if step is None:
        text(ax, cxm, 300, "Each test is replayed on a subset of the\nmeasurements that were actually taken.", 12, DGRAY, "bold")
        text(ax, cxm, 225, "Dots are individual measurements (XR teal, Blu orange).\nThe reduced design keeps the colored dots.\nChips report the confidence metrics, full → reduced.", 10, GRAY)
        return fig_to_img(fig)
    if step == "end":
        text(ax, cxm, 350, "Across the five tests", 13, DGRAY, "bold")
        text(ax, cxm, 310, f"{TOT_FULL} measurements taken  →  {TOT_NEW} needed", 14, MAG, "bold")
        text(ax, cxm, 282, f"{1 - TOT_NEW / TOT_FULL:.0%} fewer, same conclusion in every pick", 11, DGRAY)
        text(ax, cxm, 232, "reduced-design confidence\niECR 0.92 – 0.95    max GZR ≤ 0.27\nmax PR ≤ 0.19    TOST power 0.90 – 0.99", 10.5, GREEN, "bold")
        text(ax, cxm, 165, "Plan the margin and the sample size first,\nthen measure only what the decision needs.", 11, DGRAY)
        stamp(ax, cxm, 95, "RESOURCES SAVED", GREEN, angle=-6, size=15, w=270)
        return fig_to_img(fig)
    e = EX[step]
    nf, nn = e[2], e[3]
    kf = 1.0 if sub >= 1 else 0.0
    text(ax, px, py, e[0], 12, DGRAY, "bold", ha="left")
    text(ax, px, py - 20, "original design" if sub == 0 else f"reduced: {e[4]}", 9.5, MAG if sub else GRAY, ha="left")
    y = py - 52
    r1 = dots(ax, px + 42, y, nf[0], nn[0], XR_C, kf, "XR")
    y -= r1 * 21 + 12
    r2 = dots(ax, px + 42, y, nf[1], nn[1], BLU_C, kf, "Blu")
    y -= r2 * 21 + 6
    cnt = f"{sum(nf)} measurements" if sub == 0 else f"{sum(nf)} → {sum(nn)} measurements   (−{1 - sum(nn) / sum(nf):.0%})"
    text(ax, px + 42, y, cnt, 11, DGRAY if sub == 0 else GREEN, "bold", ha="left")
    if sub >= 2:
        vcol = GREEN if e[5] == "Equivalent" else RED
        stamp(ax, cxm + 95, 226, "SAME VERDICT", MAG, angle=-6, size=13, w=180)
        text(ax, cxm, 190, f"{e[5]} in all {e[6]} picks of the reduced design", 10, vcol, "bold")
        text(ax, px, 160, "confidence metrics   full → reduced", 9.5, GRAY, "bold", ha="left")
        cw, gap = 104, 6; x = px
        ie, gz, pr = e[9], e[10], e[11]
        chip(ax, x, 96, cw, "iECR", ie[0], ie[1], ie[1] >= 0.90); x += cw + gap
        chip(ax, x, 96, cw, "max GZR", gz[0], gz[1], gz[1] <= 0.30); x += cw + gap
        chip(ax, x, 96, cw, "max PR", pr[0], pr[1], pr[1] <= 0.20); x += cw + gap
        chip(ax, x, 96, cw, "TOST power", e[7], e[8], e[8] >= 0.80, fmt="{:.2f}")
        text(ax, px, 72, NOTE[step], 9.5, DGRAY, ha="left")
    return fig_to_img(fig)


frames, durs = [frame(None, 0)], [600]
for s in range(len(EX)):
    for sub, d in ((0, 400), (1, 600), (2, 1500)):
        frames.append(frame(s, sub)); durs.append(d)
frames.append(frame("end", 0)); durs.append(2200)
durs = [d * SPEED for d in durs]
pal = [f.quantize(colors=255, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE) for f in frames]
pal[0].save("saving.gif", save_all=True, append_images=pal[1:], duration=durs, loop=0, optimize=False, disposal=1)
frames[0].save("saving_f0.png"); frames[3].save("saving_f3.png"); frames[12].save("saving_f12.png"); frames[-1].save("saving_last.png")
print(len(frames), "frames,", sum(durs) / 1000, "s")
