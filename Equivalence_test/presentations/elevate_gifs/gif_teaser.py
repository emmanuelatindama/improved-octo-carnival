"""Slide 4 (teaser): the ViCell BLU qualification results as reported in memo 26-0084 (draft 3),
for the five tests reused later, ending on the question the deck then answers."""
from cartoon import *

W, H = 1120, 540
# label, n XR/Blu, mean XR/Blu, sd XR/Blu, EAC (3 sd), diff, CI lo, CI hi, equivalent
ROWS = [
    ("VCD  P3-P5 Day 3  Inoc expansion", (36, 24), (1.703, 1.676), (0.197, 0.084), 0.590, -0.028, -0.090, 0.034, True),
    ("VCD  P6 Day 3  Inoc expansion", (18, 12), (2.867, 2.865), (0.264, 0.148), 0.791, -0.002, -0.145, 0.141, True),
    ("VCD  P10 Day 6  Production", (18, 12), (10.243, 10.120), (0.538, 0.435), 1.613, -0.123, -0.440, 0.194, True),
    ("Viability  P3-P6 Day 3  Inoc expansion", (54, 36), (95.965, 95.858), (1.499, 0.676), 4.496, -0.106, -0.494, 0.281, True),
    ("Viability  P8 Day 4  n-2", (18, 12), (97.556, 95.367), (0.558, 0.414), 1.673, -2.189, -2.510, -1.868, False),
]
TX = 20
COLS = [("Test", TX + 6, "left"), ("n XR / Blu", TX + 318, "left"), ("mean XR / Blu", TX + 410, "left"), ("SD XR / Blu", TX + 535, "left"),
        ("EAC (3·SD XR)", TX + 640, "left"), ("difference [90% CI]", TX + 752, "left"), ("Equivalent", TX + 925, "left")]
PLOT_X0, PLOT_W = TX + 1020, 76
TY = H - 112
ROW_H = 54


def mini_plot(ax, x0, y, w, eac, lo, hi, ok):
    """CI bar against the ±EAC bracket, scaled so ±EAC spans 70% of w."""
    sc = (w * 0.35) / eac
    cx = x0 + w / 2
    ax.plot([x0, x0 + w], [y, y], color=LGRAY, lw=1, zorder=2)
    for s in (-1, 1):
        ax.plot([cx + s * eac * sc] * 2, [y - 9, y + 9], color=DGRAY, lw=1.5, zorder=3)
    ax.plot([cx] * 2, [y - 5, y + 5], color=GRAY, lw=1, ls=":", zorder=3)
    col = GREEN if ok else RED
    a, b = cx + lo * sc, cx + hi * sc
    a, b = max(a, x0 - 4), min(b, x0 + w + 4)
    ax.plot([a, b], [y, y], color=col, lw=5, solid_capstyle="butt", zorder=4)


def frame(k, question=False):
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "A real study, as reported: ViCell XR → ViCell BLU qualification (memo 26-0084)", 17, DGRAY, "bold", ha="left")
    text(ax, 20, H - 48, "Side-by-side cell counts on belatacept process E. TOST on each critical day with the margin EAC = 3 standard deviations of the XR measurements.",
         9.5, GRAY, ha="left")
    text(ax, 20, H - 64, "17 tests on viable cell density (VCD) and viability; 3 XR + 2 BLU instruments, 2 operators, 3 samples per unit. Five of the tests:",
         9.5, GRAY, ha="left")
    for name, x, ha in COLS:
        text(ax, x, TY, name, 9.5, DGRAY, "bold", ha=ha)
    text(ax, PLOT_X0 + PLOT_W / 2, TY, "CI / ±EAC", 9.5, DGRAY, "bold")
    ax.plot([TX, W - 20], [TY - 11, TY - 11], color=DGRAY, lw=1)
    for i, (lab, n, m, sd, eac, d, lo, hi, ok) in enumerate(ROWS):
        y = TY - 14 - i * ROW_H - ROW_H / 2
        if i >= k:
            continue
        if i % 2 == 0:
            rbox(ax, TX, y - ROW_H / 2 + 2, W - 40, ROW_H - 4, PAPER, r=4, z=0)
        text(ax, COLS[0][1], y, lab, 9.5, DGRAY, "bold", ha="left")
        text(ax, COLS[1][1], y, f"{n[0]} / {n[1]}", 10, DGRAY, ha="left")
        text(ax, COLS[2][1], y, f"{m[0]:.3f} / {m[1]:.3f}", 10, DGRAY, ha="left")
        text(ax, COLS[3][1], y, f"{sd[0]:.3f} / {sd[1]:.3f}", 10, DGRAY, ha="left")
        text(ax, COLS[4][1], y, f"±{eac:.3f}", 10, DGRAY, ha="left")
        text(ax, COLS[5][1], y, f"{d:+.3f} [{lo:+.3f}, {hi:+.3f}]", 9.5, DGRAY, ha="left")
        if ok:
            text(ax, COLS[6][1] + 22, y, "Yes", 10.5, GREEN, "bold", ha="left"); check(ax, COLS[6][1] + 8, y, s=10, color=GREEN, lw=3)
        else:
            text(ax, COLS[6][1] + 22, y, "No", 10.5, RED, "bold", ha="left"); cross(ax, COLS[6][1] + 8, y, s=9, color=RED, lw=3)
        mini_plot(ax, PLOT_X0, y, PLOT_W, eac, lo, hi, ok)
    yq = TY - 14 - len(ROWS) * ROW_H - 18
    if k >= len(ROWS):
        text(ax, TX + 6, yq, "Verdicts as reported: 4 equivalent, 1 not. 240 measurements for these five tests; margin fixed at 3·SD by convention.", 9.5, GRAY, ha="left")
    if question:
        rbox(ax, TX, 22, W - 40, yq - 40, "#F8E6F7", ec=MAG, lw=2, r=10, z=6)
        text(ax, W / 2, yq - 58 + 22, "What would our work have improved here?", 18, MAG, "bold", z=8)
        chips = ["Regulatory defensibility", "Resource cost savings", "Internal decision speed", "Cleaner vendor / CMO agreements"]
        cw = 250; x = W / 2 - (len(chips) * cw + 3 * 12) / 2
        for c in chips:
            rbox(ax, x, 36, cw, 30, "white", ec=MAG, lw=1.2, r=8, z=7)
            text(ax, x + cw / 2, 51, c, 9.5, DGRAY, "bold", z=8)
            x += cw + 12
    return fig_to_img(fig)


frames, durs = [frame(0)], [500]
for k in range(1, len(ROWS) + 1):
    frames.append(frame(k)); durs.append(800)
frames.append(frame(len(ROWS), question=True)); durs.append(2600)
durs = [d * SPEED for d in durs]
pal = [f.quantize(colors=255, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE) for f in frames]
pal[0].save("teaser.gif", save_all=True, append_images=pal[1:], duration=durs, loop=0, optimize=False, disposal=1)
frames[5].save("teaser_rows.png"); frames[-1].save("teaser_last.png")
print(len(frames), "frames", sum(durs) / 1000, "s")
