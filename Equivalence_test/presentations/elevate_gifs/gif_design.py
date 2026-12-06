"""Slide 5: the factorial design builds up to 10,368 scenarios."""
from cartoon import *

W, H = 1000, 560
FACTORS = [("mean / σ", "μ/σ", 6, TEAL), ("spec / σ", "S/σ", 3, TEAL), ("pre sample", "n_pre", 8, PURPLE),
           ("post / pre n", "n_post/n_pre", 4, PURPLE), ("σ ratio", "σ_post/σ_pre", 6, ORANGE), ("off-centre", "κ", 4, ORANGE)]
CUM = []
p = 1
for _, _, c, _ in FACTORS:
    p *= c
    CUM.append(p)


def frame(stage, t):
    """stage 0..5: factor cards; 6: exclusions; 7: multiply out; 8: per-scenario output."""
    fig, ax = canvas(W, H)
    text(ax, 24, H - 30, "A factorial Monte Carlo study of the four methods", 19, DGRAY, "bold", ha="left")
    cw, gap, x0, y0 = 148, 14, 24, 360
    for i, (name, sym, cnt, col) in enumerate(FACTORS):
        x = x0 + i * (cw + gap)
        lit = i < stage or (i == stage and stage <= 5)
        a = 1.0 if lit else 0.25
        rbox(ax, x, y0, cw, 130, col if lit else LGRAY, r=12, z=2, alpha=a)
        text(ax, x + cw / 2, y0 + 104, name, 12, "white" if lit else DGRAY, "bold", alpha=a)
        text(ax, x + cw / 2, y0 + 78, sym, 11, "white" if lit else DGRAY, alpha=a)
        text(ax, x + cw / 2, y0 + 36, f"{cnt}", 30, "white" if lit else DGRAY, "bold", alpha=a)
        text(ax, x + cw / 2, y0 + 12, "levels", 10, "white" if lit else DGRAY, alpha=a)
        if i < 5:
            text(ax, x + cw + gap / 2, y0 + 65, "×", 20, GRAY, "bold")
    # running product
    if stage <= 5:
        prev = CUM[stage - 1] if stage > 0 else 1
        val = prev + (CUM[stage] - prev) * ease(t)
        text(ax, W / 2, 285, f"{int(round(val)):,} combinations", 26, DGRAY, "bold")
    elif stage == 6:
        val = 13824 - (13824 - 10368) * ease(t)
        text(ax, W / 2, 285, f"{int(round(val)):,} combinations", 26, DGRAY, "bold")
        text(ax, W / 2, 240, "− infeasible cells (n_post outside 4 … 30)", 14, RED, "bold", alpha=min(1, t * 3))
    else:
        text(ax, W / 2, 285, "10,368 scenarios", 26, MAG, "bold")
    if stage >= 7:
        a = ease(t) if stage == 7 else 1.0
        chips = [("× 4 methods", TEAL), ("× 20 true shifts δ", PURPLE), ("× 5,000 replicates", ORANGE)]
        for i, (s, c) in enumerate(chips):
            rbox(ax, 110 + i * 270, 190, 240, 44, c, r=10, z=2, alpha=a)
            text(ax, 230 + i * 270, 212, s, 13, "white", "bold", alpha=a)
        text(ax, W / 2, 150, "≈ 4.1 billion simulated TOST + t-test pairs", 17, DGRAY, "bold", alpha=a)
    if stage >= 8:
        a = ease(t)
        rbox(ax, 90, 30, 820, 90, PAPER, ec=MAG, lw=2, r=12, z=2, alpha=a)
        text(ax, W / 2, 95, "every scenario → ECR, GZR, PR curves over δ  →  one score per margin: iECR", 14, DGRAY, "bold", alpha=a)
        text(ax, W / 2, 58, "the baseline scenario (next slide) is one cell of this grid", 12, MAG, alpha=a)
    return fig_to_img(fig)


frames = []
for stage in range(9):
    n = 4 if stage <= 5 else 6
    for i in range(n):
        frames.append(frame(stage, i / (n - 1)))
save_gif(frames, "design.gif", duration=220, hold_last=3000)
frames[-1].save("design_last.png")
frames[14].save("design_mid.png")
print(len(frames))
