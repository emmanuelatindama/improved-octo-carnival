"""Slide 6: four margins, one drifting process (baseline scenario)."""
import json
from cartoon import *

D = json.load(open("data.json"))["baseline"]
shifts = np.array(D["shifts"]); eacs = D["eacs"]; curves = D["curves"]; iecr = D["iECR"]
COL = {"A": "#3B9EDC", "B": "#F5A623", "C": "#6CC04A", "D": "#E8407A"}
NAME = {"A": "A: σ-Scaled", "B": "B: %-of-Mean", "C": "C: Effect-Size", "D": "D: Ppk-Informed"}
W, H = 1100, 600
XS = np.linspace(-4.5, 7.5, 500)
PX0, PX1, PY0, PY1 = 70, 1040, 345, 540
BX0, BX1, BY0, BY1 = 70, 1040, 70, 270


def px(u): return PX0 + (u + 4.5) / 12.0 * (PX1 - PX0)
def py(v): return PY0 + v * (PY1 - PY0) * 0.42
def bx(u): return BX0 + u / 4.0 * (BX1 - BX0)
def by(v): return BY0 + v * (BY1 - BY0)


def zone_label(M, i):
    e, g, p = curves[M]["ECR"][i], curves[M]["GZR"][i], curves[M]["PR"][i]
    if e >= max(g, p):
        return ("concordant", GREEN)
    return ("gray zone", "#B8860B") if g >= p else ("paradox", RED)


def frame(i):
    d = shifts[i]
    fig, ax = canvas(W, H)
    text(ax, 24, H - 28, f"Baseline scenario: four margins, one drifting process     true shift δ = {d:.1f}σ", 17, DGRAY, "bold", ha="left")
    # top: distributions
    ax.plot([PX0, PX1], [PY0, PY0], color=DGRAY, lw=1.2)
    for u in range(-4, 8, 2):
        text(ax, px(u), PY0 - 14, f"{u:+d}σ" if u else "0", 9, GRAY)
    ypre, ypost = bell(XS, 0, 1), bell(XS, d, 1)
    ax.fill_between(px(XS), PY0, py(ypre), color=TEAL, alpha=0.3, zorder=3); ax.plot(px(XS), py(ypre), color=TEAL, lw=2)
    ax.fill_between(px(XS), PY0, py(ypost), color=ORANGE, alpha=0.3, zorder=3); ax.plot(px(XS), py(ypost), color=ORANGE, lw=2)
    text(ax, PX1 - 8, PY1 - 8, "pre-change", 10, TEAL, "bold", ha="right"); text(ax, PX1 - 8, PY1 - 26, "post-change", 10, ORANGE, "bold", ha="right")
    # margin brackets stacked above the axis, longest at the bottom
    order = sorted(eacs, key=lambda m: eacs[m])
    for k, M in enumerate(order):
        yy = PY1 - 8 - k * 18
        e = eacs[M]
        ax.plot([px(-e), px(e)], [yy, yy], color=COL[M], lw=5, solid_capstyle="butt", zorder=4)
        for s in (-1, 1):
            ax.plot([px(s * e)] * 2, [yy - 5, yy + 5], color=COL[M], lw=2.5)
        text(ax, px(e) + 8, yy, f"{M}  ±{e:.2f}σ", 9.5, COL[M], "bold", ha="left")
        lab, c = zone_label(M, i)
        rbox(ax, 760, yy - 8, 110, 17, c, r=5, z=5, alpha=0.9)
        text(ax, 815, yy, lab, 9, "white", "bold", z=6)
    text(ax, 815, PY1 - 8 + 16, "verdict pattern now", 9, GRAY)
    # bottom: ECR curves drawn up to i
    ax.add_patch(Rectangle((BX0, BY0), BX1 - BX0, BY1 - BY0, fc="white", ec=DGRAY, lw=1.2, zorder=1))
    for v in (0, 0.5, 1.0):
        ax.plot([BX0, BX1], [by(v)] * 2, color=LGRAY, lw=1, zorder=1); text(ax, BX0 - 8, by(v), f"{v:.1f}", 9, GRAY, ha="right")
    for u in range(0, 5):
        text(ax, bx(u), BY0 - 14, f"{u}", 9, GRAY)
    text(ax, (BX0 + BX1) / 2, BY0 - 32, "true standardized shift δ/σ", 10, GRAY)
    text(ax, BX0 + 8, BY1 + 12, "ECR(δ): probability the two tests agree", 11, DGRAY, "bold", ha="left")
    for M in "ABCD":
        e = np.array(curves[M]["ECR"])
        ax.plot(bx(shifts[: i + 1]), by(e[: i + 1]), color=COL[M], lw=2.5, zorder=4)
        ax.plot(bx(shifts[i]), by(e[i]), "o", color=COL[M], ms=6, zorder=5)
    ax.plot([bx(d)] * 2, [BY0, BY1], color=GRAY, lw=1, ls=":", zorder=3)
    # legend / iECR readout (area under the curve so far)
    for k, M in enumerate("ABCD"):
        e = np.array(curves[M]["ECR"])
        area = np.trapezoid(e[: i + 1], shifts[: i + 1]) / 4.0
        yy = BY1 - 22 - k * 20
        ax.plot([BX1 - 250, BX1 - 225], [yy] * 2, color=COL[M], lw=3)
        text(ax, BX1 - 218, yy, f"{NAME[M]}   iECR so far {area:.3f}", 9.5, DGRAY, ha="left")
    if i == len(shifts) - 1:
        rbox(ax, BX0 + 12, BY0 + 10, 250, 26, PAPER, ec=MAG, lw=1.5, r=6, z=6)
        text(ax, BX0 + 137, BY0 + 23, "ranking here: D > A > C > B", 10, MAG, "bold", z=8)
    return fig_to_img(fig)


frames = [frame(i) for i in range(0, len(shifts), 1)]
save_gif(frames, "oc.gif", duration=160, hold_last=3000, hold_first=900)
frames[12].save("oc_mid.png"); frames[-1].save("oc_last.png")
print(len(frames))
