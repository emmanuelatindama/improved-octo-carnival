"""Four small cartoon GIFs, one per business use case (560x340 each)."""
from cartoon import *

W, H = 560, 340


def vial(ax, x, y, s=1.0, color=TEAL, z=4, alpha=1.0):
    rbox(ax, x - 11 * s, y, 22 * s, 36 * s, color, r=5 * s, z=z, alpha=alpha)
    ax.add_patch(Rectangle((x - 6 * s, y + 36 * s), 12 * s, 8 * s, fc=DGRAY, zorder=z, alpha=alpha))
    ax.add_patch(Rectangle((x - 7 * s, y + 4 * s), 14 * s, 14 * s, fc="white", alpha=0.6 * alpha, zorder=z + 1))


# ------------------------------------------------------------------ UC1: regulatory
def uc1_frame(t):
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "Will the margin survive an audit?", 15, DGRAY, "bold", ha="left")
    document(ax, 40, 50, 180, 230, lines=5, color=TEAL, title="Protocol")
    # highlighted margin line on the doc
    rbox(ax, 50, 146, 160, 24, "#FBE3F9", r=4, z=4)
    text(ax, 130, 158, "margin  Δ = ?", 11, MAG, "bold", z=6)
    # auditor + magnifier sweeping the document
    person(ax, 300, 40, h=135, shirt=DGRAY, glasses=True)
    sweep = ease(min(t / 0.35, 1))
    mx = 70 + 120 * sweep
    my = 160 + 20 * np.sin(sweep * np.pi)
    magnifier(ax, mx, my, r=30)
    # two candidate chips on the right
    for i, (lbl, col) in enumerate([("picked-to-fit number", RED), ("data-driven margin", GREEN)]):
        y = 205 - i * 95
        rbox(ax, 350, y, 200, 60, PAPER, ec=LGRAY, r=10, z=3)
        text(ax, 450, y + 40, lbl, 10.5, DGRAY, "bold")
        if i == 0 and t > 0.4:
            cross(ax, 450, y + 14, s=18)
            text(ax, 450, y - 12, "remediation / resubmission", 9, RED)
        if i == 1 and t > 0.6:
            check(ax, 450, y + 12, s=20)
            text(ax, 450, y - 12, "holds up under scrutiny", 9, GREEN)
    if t > 0.8:
        stamp(ax, 130, 85, "DEFENSIBLE", GREEN, size=13, w=145, angle=-8)
    return fig_to_img(fig)


# ------------------------------------------------------------------ UC2: cost savings
def uc2_frame(t):
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "Size the study before the change starts", 15, DGRAY, "bold", ha="left")
    lanes = [("plan first: n & monitoring limits", TEAL, 215), ("find out afterwards", RED, 85)]
    for lbl, col, y in lanes:
        rbox(ax, 20, y - 10, 400, 95, PAPER, ec=LGRAY, r=10, z=1)
        text(ax, 30, y + 72, lbl, 11.5, col, "bold", ha="left")
    # top lane: one study of 6 vials, check at the end
    n_top = int(round(6 * ease(min(t / 0.45, 1))))
    for i in range(n_top):
        vial(ax, 60 + i * 34, 215, color=TEAL)
    if t > 0.5:
        check(ax, 300, 240, s=22)
        text(ax, 355, 238, "once", 12, GREEN, "bold")
    # bottom lane: study, fail, repeat study
    n1 = int(round(6 * ease(min(t / 0.45, 1))))
    for i in range(n1):
        vial(ax, 60 + i * 34, 85, color=RED)
    if t > 0.5:
        cross(ax, 282, 110, s=16)
    n2 = int(round(5 * ease((t - 0.55) / 0.3))) if t > 0.55 else 0
    for i in range(n2):
        vial(ax, 300 + i * 26, 85, s=0.8, color=RED, alpha=0.9)
    if t > 0.85:
        text(ax, 372, 150, "repeat", 11, RED, "bold")
    # coin stacks on the right
    text(ax, 490, 288, "cost", 12, DGRAY, "bold")
    coin_stack(ax, 490, 220, 2.5 * ease(min(t / 0.45, 1)), color=TEAL)
    coin_stack(ax, 490, 60, 2.5 * ease(min(t / 0.45, 1)) + (4 * ease((t - 0.55) / 0.35) if t > 0.55 else 0), color=RED)
    if t > 0.85:
        text(ax, 490, 165, "saved", 11, GREEN, "bold")
    return fig_to_img(fig)


# ------------------------------------------------------------------ UC3: decision speed
def uc3_frame(t):
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "From debate to a number, in minutes", 15, DGRAY, "bold", ha="left")
    fade = max(0.0, 1 - ease((t - 0.3) / 0.3))
    person(ax, 60, 40, h=110, shirt=TEAL)
    person(ax, 170, 40, h=110, shirt=ORANGE)
    speech(ax, 15, 190, 120, 36, "use 1.5σ…", size=10.5, tail="left", alpha=fade)
    speech(ax, 135, 230, 110, 36, "no, 2σ!", size=10.5, tail="left", alpha=fade)
    if t > 0.55:
        speech(ax, 45, 200, 170, 40, "look at the number", color="#D8F0E3", tc=GREEN, size=10.5,
               tail="left", alpha=ease((t - 0.55) / 0.2))
    stopwatch(ax, 275, 110, r=38, frac=ease(min(t / 0.8, 1)))
    text(ax, 275, 50, "2 minutes", 11, MAG, "bold")
    gx, gy, r = 440, 150, 70
    val = 0.93 * ease(min(t / 0.7, 1))
    gauge(ax, gx, gy, r=r, value=val)
    text(ax, gx, gy - 16, "iECR of the proposed margin", 9.5, DGRAY, "bold", z=9)
    a = np.pi * (1 - 0.95)
    ax.plot([gx + np.cos(a) * (r + 2), gx + np.cos(a) * (r + 16)], [gy + np.sin(a) * (r + 2), gy + np.sin(a) * (r + 16)],
            color=MAG, lw=3, zorder=8)
    text(ax, gx, gy + r + 24, "▌ calibrated optimum = 0.95", 9.5, MAG, "bold")
    if t > 0.75:
        rbox(ax, 318, 24, 237, 56, "white", ec=MAG, lw=2, r=8, z=6)
        text(ax, 436, 63, "proposed 0.93  vs  optimum 0.95", 8.5, DGRAY, "bold", z=9)
        text(ax, 436, 40, "cost of your choice: 0.02", 10, MAG, "bold", z=9)
    return fig_to_img(fig)


# ------------------------------------------------------------------ UC4: CMO agreements
def uc4_frame(t):
    fig, ax = canvas(W, H)
    text(ax, 20, H - 26, "Agree what 'pass' means before the runs", 15, DGRAY, "bold", ha="left")
    building(ax, 30, 60, 100, 150, TEAL, label="Sponsor")
    building(ax, 430, 60, 100, 150, ORANGE, label="CMO")
    written = ease(min(t / 0.6, 1))
    document(ax, 180, 120, 200, 180, lines=3, color=DGRAY, title="Qualification agreement",
             written=written, line_labels=["Δ = 1.5 σ", "iECR ≈ 0.93", "pass = TOST in Δ"], line_size=11)
    close = ease((t - 0.6) / 0.3) if t > 0.6 else 0.0
    handshake(ax, 280, 78, s=0.62, close=close)
    if t > 0.92:
        stamp(ax, 335, 138, "NO AMBIGUITY", GREEN, size=11, w=150, angle=-8)
    return fig_to_img(fig)


N = 26
for name, fn in [("uc1", uc1_frame), ("uc2", uc2_frame), ("uc3", uc3_frame), ("uc4", uc4_frame)]:
    frames = [fn(i / (N - 1)) for i in range(N)]
    save_gif(frames, f"{name}.gif", duration=180, hold_last=2600)
    frames[-1].save(f"{name}_last.png")
    frames[12].save(f"{name}_mid.png")
    print(name, "done")
