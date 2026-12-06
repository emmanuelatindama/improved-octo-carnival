from cartoon import *

W, H = 1100, 600
XS = np.linspace(-4.6, 4.6, 400)
PX0, PX1, PY0, PY1 = 90, 760, 150, 345


def px(u):
    return PX0 + (u + 4.6) / 9.2 * (PX1 - PX0)


def py(v):
    return PY0 + v * (PY1 - PY0) * 0.82


def frame(m, shift, phase, caption, verdict, vcolor, smoke, sub=None, objective=False):
    fig, ax = canvas(W, H)
    text(ax, 30, H - 34, "A process changes  →  prove the product did not", 20, DGRAY, "bold", ha="left")
    factory(ax, 60, 445, 120, 70, TEAL, smoke, label="pre-change")
    factory(ax, 300, 445, 120, 70, ORANGE, smoke, label="post-change")
    ax.add_patch(FancyArrowPatch((195, 480), (285, 480), arrowstyle="-|>", mutation_scale=22, lw=3,
                                 color=GRAY, zorder=3))
    text(ax, 240, 500, "change", 11, GRAY)
    person(ax, 930, 410, h=140, shirt=DGRAY, clipboard=True, glasses=True)
    speech(ax, 540, 470, 270, 44, "ICH Q5E / FDA: show equivalence", color=LGRAY, size=12, tail="right")
    # axis + curves
    ax.plot([PX0, PX1], [PY0, PY0], color=DGRAY, lw=1.5, zorder=3)
    for u in (-4, -2, 0, 2, 4):
        ax.plot([px(u)] * 2, [PY0, PY0 - 6], color=DGRAY, lw=1.2)
        text(ax, px(u), PY0 - 18, f"{u:+d}σ" if u else "0", 10, GRAY)
    text(ax, (PX0 + PX1) / 2, PY0 - 40, "quality attribute: post − pre difference (σ units)", 11, GRAY)
    ypre = bell(XS, 0, 1)
    ypost = bell(XS, shift, 1)
    ax.fill_between(px(XS), PY0, py(ypre), color=TEAL, alpha=0.35, zorder=4)
    ax.plot(px(XS), py(ypre), color=TEAL, lw=2.5, zorder=5)
    ax.fill_between(px(XS), PY0, py(ypost), color=ORANGE, alpha=0.35, zorder=4)
    ax.plot(px(XS), py(ypost), color=ORANGE, lw=2.5, zorder=5)
    # margin bracket
    ax.add_patch(Rectangle((px(-m), PY0), px(m) - px(-m), PY1 - PY0 + 10, fc=MAG, alpha=0.08, zorder=2))
    for sgn in (-1, 1):
        ax.plot([px(sgn * m)] * 2, [PY0, PY1 + 10], color=MAG, lw=3, ls="--", zorder=6)
    ax.annotate("", (px(m), PY1 + 2), (px(-m), PY1 + 2),
                arrowprops=dict(arrowstyle="<->", color=MAG, lw=2.2), zorder=6)
    text(ax, px(0), PY1 + 22, f"equivalence margin  ±{m:.1f}σ", 13, MAG, "bold")
    # phase panel
    rbox(ax, 785, 150, 300, 190, PAPER, ec=LGRAY, r=14, z=2)
    text(ax, 935, 318, phase, 15, DGRAY, "bold")
    if verdict:
        stamp(ax, 935, 250, verdict, vcolor, size=16, w=250)
    if sub:
        text(ax, 935, 180, sub, 11.5, vcolor, "bold")
    # caption bar
    rbox(ax, 30, 22, 1040, 62, MAG if objective else LGRAY, r=12, z=2)
    text(ax, 550, 53, caption, 15.5, "white" if objective else DGRAY, "bold")
    return fig_to_img(fig)


frames = []
k = [0]


def add(n, f):
    for i in range(n):
        frames.append(f(i / max(n - 1, 1), k[0]))
        k[0] += 1


add(8, lambda t, k: frame(0.6 + 0.9 * ease(t), 0.0, "a candidate margin",
                          "Pre-specify a margin Δ, then test equivalence with TOST",
                          "EQUIVALENT ✓" if t > 0.6 else "", GREEN, k * 0.08,
                          "both tests agree" if t > 0.6 else None))
add(14, lambda t, k: frame(1.5 + 2.0 * ease(t), 1.3 * ease(min(1, t * 1.4)), "too wide",
                           "Too wide: a real shift slips through as 'equivalent'",
                           "PASSES… but shifted!" if t > 0.55 else "", RED, k * 0.08,
                           "a real shift goes undetected" if t > 0.55 else None))
add(14, lambda t, k: frame(3.5 - 3.0 * ease(t), 1.3 * (1 - ease(min(1, t * 1.4))), "too narrow",
                           "Too narrow: a good, unchanged process is rejected",
                           "FAILS… but unchanged!" if t > 0.55 else "", ORANGE, k * 0.08,
                           "a good process is rejected" if t > 0.55 else None))
add(10, lambda t, k: frame(0.5 + 1.0 * ease(t), 0.0, "a coherent margin",
                           "Objective: score any candidate margin for coherence — before it enters the protocol",
                           "COHERENT ✓" if t > 0.6 else "", GREEN, k * 0.08,
                           "scored before the protocol" if t > 0.6 else None, objective=True))
save_gif(frames, "objective.gif", duration=190, hold_last=2600)
frames[13].save("objective_f13.png")
frames[-1].save("objective_last.png")
print(len(frames))
