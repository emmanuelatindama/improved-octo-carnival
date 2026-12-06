"""Slide 9: sweep each method's tuning parameter; the star lands on theta*."""
import json
import matplotlib.pyplot as plt
from cartoon import *

T = json.load(open("data.json"))["tuning"]
COL = {"A": "#3B9EDC", "B": "#F5A623", "C": "#6CC04A", "D": "#E8407A"}
PNAME = {"A": "λ", "B": "λ%", "C": "ES", "D": "ρ"}
TITLE = {"A": "Method A: σ-Scaled", "B": "Method B: %-of-Mean", "C": "Method C: Effect-Size", "D": "Method D: Ppk-Informed"}
N = 15


def frame(k):
    """k = number of grid points revealed (1..15); k > 15 = final with stars."""
    fig, axes = plt.subplots(2, 2, figsize=(9.4, 6.0), dpi=100)
    fig.patch.set_facecolor("white")
    fig.subplots_adjust(left=0.08, right=0.98, top=0.88, bottom=0.1, hspace=0.55, wspace=0.3)
    fig.suptitle("Fine sweep of each tuning parameter on the 162-scenario subset  (mean iECR)", fontsize=13, color=DGRAY, fontweight="bold", x=0.08, ha="left")
    for ax, M in zip(axes.ravel(), "ABCD"):
        x, y = np.array(T[M]["x"]), np.array(T[M]["y"])
        n = min(k, N)
        ax.plot(x, y, color=LGRAY, lw=1, zorder=1)
        ax.plot(x[:n], y[:n], "-o", color=COL[M], lw=2.2, ms=4, zorder=3)
        ax.plot(x[n - 1], y[n - 1], "o", color=COL[M], ms=9, zorder=4)
        ax.set_title(TITLE[M], fontsize=11, color=DGRAY, fontweight="bold", loc="left")
        ax.set_xlabel(PNAME[M], fontsize=10, color=DGRAY); ax.set_ylabel("iECR", fontsize=10, color=DGRAY)
        ax.tick_params(labelsize=8.5, colors=DGRAY)
        for s in ("top", "right"):
            ax.spines[s].set_visible(False)
        ax.set_xlim(x.min() - 0.05 * (x.max() - x.min()), x.max() + 0.05 * (x.max() - x.min()))
        pad = (y.max() - y.min()) * 0.25
        ax.set_ylim(y.min() - pad, y.max() + pad * 1.6)
        ax.text(x[n - 1], y[n - 1] + pad * 0.35, f"{y[n - 1]:.3f}", fontsize=8.5, color=COL[M], ha="center", fontweight="bold")
        if k > N:
            i = int(np.argmax(y))
            ax.axvline(x[i], color=DGRAY, lw=1, ls=":")
            ax.plot(x[i], y[i], marker="*", color=MAG, ms=18, zorder=6, mec="white")
            ax.text(x[i], y.max() + pad * 1.05, f"θ* = {x[i]:.3f}   peak iECR {y[i]:.3f}", fontsize=9.5, color=MAG, ha="center", fontweight="bold")
        # the paper's prespecified default
        default = {"A": 1.5, "B": 0.05, "C": 1.5, "D": 0.8}[M]
        if x.min() <= default <= x.max():
            ax.axvline(default, color=GRAY, lw=1, ls="--", alpha=0.6)
            ax.text(default, y.min() - pad * 0.7, "default", fontsize=7.5, color=GRAY, ha="center")
    return fig_to_img(fig)


frames = [frame(k) for k in range(1, N + 1)] + [frame(N + 1)] * 2
save_gif(frames, "tuning.gif", duration=260, hold_last=3500)
frames[-1].save("tuning_last.png"); frames[7].save("tuning_mid.png")
print(len(frames))
