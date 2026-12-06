"""Slide 7: full-grid ranking (Table 5) as growing bars."""
from cartoon import *

W, H = 620, 430
ROWS = [("A: σ-Scaled", 0.872, 0.107, 0.092, 0.036, "#3B9EDC"),
        ("C: Effect-Size", 0.822, 0.101, 0.013, 0.165, "#6CC04A"),
        ("D: Ppk-Informed", 0.808, 0.112, 0.172, 0.020, "#E8407A"),
        ("B: %-of-Mean", 0.800, 0.112, 0.146, 0.054, "#F5A623")]
X0, X1 = 170, 560


def frame(t):
    fig, ax = canvas(W, H)
    text(ax, 16, H - 26, "Mean iECR across all 10,368 scenarios", 15, DGRAY, "bold", ha="left")
    text(ax, 16, H - 48, "bars grow to the Table 5 means; whiskers = ±1 sd across scenarios", 9.5, GRAY, ha="left")
    for i, (name, m, sd, gzr, pr, col) in enumerate(ROWS):
        y = 312 - i * 68
        text(ax, X0 - 10, y + 14, name, 11.5, DGRAY, "bold", ha="right")
        g = ease(min(1, max(0, (t - i * 0.12) / 0.5)))
        w = (X1 - X0) * m * g
        rbox(ax, X0, y, w, 28, col, r=6, z=3)
        if g >= 1:
            ax.plot([X0 + (X1 - X0) * (m - sd), X0 + (X1 - X0) * (m + sd)], [y + 14] * 2, color=DGRAY, lw=1.5, zorder=5)
            ax.plot([X0 + (X1 - X0) * (m + sd)] * 2, [y + 8, y + 20], color=DGRAY, lw=1.5, zorder=5)
            text(ax, X0 + w - 8, y + 14, f"{m:.3f}", 12, "white", "bold", ha="right", z=7)
            text(ax, X0 - 10, y - 4, f"iGZR {gzr:.3f}   iPR {pr:.3f}", 9, GRAY, ha="right")
    ax.plot([X0, X0], [20, 350], color=DGRAY, lw=1.2)
    for v in (0.0, 0.5, 1.0):
        x = X0 + (X1 - X0) * v
        ax.plot([x, x], [20, 350], color=LGRAY, lw=1, zorder=1)
        text(ax, x, 8, f"{v:.1f}", 9, GRAY)
    if t > 0.9:
        rbox(ax, 172, 44, 432, 34, PAPER, ec=MAG, lw=1.5, r=8, z=6)
        text(ax, 388, 61, "ranking A > C > D > B holds at every n_pre and shift limit", 9.5, MAG, "bold", z=8)
    return fig_to_img(fig)


N = 26
frames = [frame(i / (N - 1)) for i in range(N)]
save_gif(frames, "results.gif", duration=170, hold_last=3000)
frames[-1].save("results_last.png")
print(len(frames))
