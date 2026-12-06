"""Flat cartoon primitives + GIF writer (matplotlib + Pillow)."""
import io
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.transforms as mtransforms
from matplotlib.patches import (Rectangle, FancyBboxPatch, Circle, Polygon, Ellipse,
                                Wedge, FancyArrowPatch)
from PIL import Image

MAG, TEAL, ORANGE, RED, PURPLE = "#BE2BBB", "#0E6E8C", "#ED7D31", "#C0392B", "#8E2A8B"
GRAY, DGRAY, LGRAY, PAPER = "#8C8585", "#595454", "#E6E1DF", "#F6F3F1"
GREEN, GOLD, BLUE, SKIN = "#2E8B57", "#D4A017", "#2E86C1", "#F3C9A0"
plt.rcParams["font.family"] = "DejaVu Sans"


def canvas(w=1100, h=600, dpi=100, bg="white"):
    fig = plt.figure(figsize=(w / dpi, h / dpi), dpi=dpi)
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, w)
    ax.set_ylim(0, h)
    ax.axis("off")
    fig.patch.set_facecolor(bg)
    return fig, ax


def fig_to_img(fig):
    buf = io.BytesIO()
    fig.savefig(buf, format="png", dpi=fig.dpi, facecolor=fig.get_facecolor())
    plt.close(fig)
    buf.seek(0)
    return Image.open(buf).convert("RGB")


SPEED = 4  # playback slow-down factor (1 = original timing); 4 = quarter speed for live narration


def save_gif(frames, path, duration=170, hold_last=2200, hold_first=0):
    durs = [duration] * len(frames)
    durs[-1] = hold_last
    if hold_first:
        durs[0] = hold_first
    durs = [x * SPEED for x in durs]
    pal = [f.quantize(colors=255, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE)
           for f in frames]
    pal[0].save(path, save_all=True, append_images=pal[1:], duration=durs, loop=0,
                optimize=False, disposal=1)
    return path


def ease(t):
    t = min(max(t, 0.0), 1.0)
    return t * t * (3 - 2 * t)


# ---------- primitives (pixel coordinates, y up) ----------
def rbox(ax, x, y, w, h, fc, ec="none", lw=1.5, r=12, z=2, alpha=1.0):
    p = FancyBboxPatch((x, y), w, h, boxstyle=f"round,pad=0,rounding_size={r}",
                       fc=fc, ec=ec, lw=lw, zorder=z, alpha=alpha)
    ax.add_patch(p)
    return p


def text(ax, x, y, s, size=14, color=DGRAY, weight="normal", ha="center", va="center", z=5, **kw):
    return ax.text(x, y, s, fontsize=size, color=color, fontweight=weight, ha=ha, va=va,
                   zorder=z, **kw)


def factory(ax, x, y, w=150, h=90, color=TEAL, smoke=0.0, label=None, z=3):
    """Flat factory: body, saw-tooth roof, chimney, windows, smoke puffs (phase 0..1)."""
    ax.add_patch(Rectangle((x, y), w, h * 0.62, fc=color, ec="none", zorder=z))
    n = 3
    sw = w / n
    for i in range(n):
        ax.add_patch(Polygon([(x + i * sw, y + h * 0.62), (x + i * sw, y + h),
                              (x + (i + 1) * sw, y + h * 0.62)], fc=color, ec="none", zorder=z))
    cx = x + w * 0.82
    ax.add_patch(Rectangle((cx, y + h * 0.62), w * 0.11, h * 0.55, fc=color, ec="none", zorder=z))
    for i in range(3):
        ax.add_patch(Rectangle((x + w * (0.1 + 0.28 * i), y + h * 0.22), w * 0.16, h * 0.22,
                               fc="white", ec="none", zorder=z + 1, alpha=0.85))
    ax.add_patch(Rectangle((x + w * 0.42, y), w * 0.16, h * 0.2, fc="white", ec="none",
                           zorder=z + 1, alpha=0.85))
    for k in range(3):
        ph = (smoke + k * 0.33) % 1.0
        r = 7 + 9 * ph
        yy = y + h * 1.17 + 55 * ph
        xx = cx + w * 0.055 + 14 * np.sin(ph * 3.14) * (1 if k % 2 else -1)
        ax.add_patch(Circle((xx, yy), r, fc=LGRAY, ec="none", alpha=max(0, 0.9 - ph), zorder=z - 1))
    if label:
        text(ax, x + w / 2, y - 18, label, 13, color, "bold")


def person(ax, x, y, h=120, shirt=BLUE, z=4, arm_up=False, clipboard=False, glasses=False):
    """Simple flat person standing with feet at (x, y)."""
    hw = h * 0.16
    ax.add_patch(Circle((x, y + h * 0.86), h * 0.12, fc=SKIN, ec="none", zorder=z))
    ax.add_patch(Wedge((x, y + h * 0.90), h * 0.125, 0, 180, fc=DGRAY, ec="none", zorder=z + 1))
    if glasses:
        for dx in (-h * 0.045, h * 0.045):
            ax.add_patch(Circle((x + dx, y + h * 0.855), h * 0.035, fc="none", ec=DGRAY, lw=1.5,
                                zorder=z + 2))
    rbox(ax, x - hw, y + h * 0.36, 2 * hw, h * 0.4, shirt, r=h * 0.08, z=z)
    ax.add_patch(Rectangle((x - hw * 0.9, y), hw * 0.75, h * 0.37, fc=DGRAY, ec="none", zorder=z))
    ax.add_patch(Rectangle((x + hw * 0.15, y), hw * 0.75, h * 0.37, fc=DGRAY, ec="none", zorder=z))
    if arm_up:
        ax.plot([x + hw, x + hw * 2.2], [y + h * 0.7, y + h * 0.95], color=shirt, lw=h * 0.07,
                solid_capstyle="round", zorder=z - 1)
    else:
        ax.plot([x + hw, x + hw * 2.0], [y + h * 0.7, y + h * 0.45], color=shirt, lw=h * 0.07,
                solid_capstyle="round", zorder=z - 1)
    ax.plot([x - hw, x - hw * 2.0], [y + h * 0.7, y + h * 0.45], color=shirt, lw=h * 0.07,
            solid_capstyle="round", zorder=z - 1)
    if clipboard:
        rbox(ax, x + hw * 1.3, y + h * 0.38, h * 0.26, h * 0.34, "white", ec=DGRAY, lw=1.5, r=3,
             z=z + 1)
        for i in range(3):
            ax.plot([x + hw * 1.6, x + hw * 1.3 + h * 0.2], [y + h * 0.62 - i * h * 0.08] * 2,
                    color=GRAY, lw=2, zorder=z + 2)
        ax.add_patch(Rectangle((x + hw * 1.3 + h * 0.08, y + h * 0.69), h * 0.1, h * 0.05,
                               fc=DGRAY, zorder=z + 2))


def document(ax, x, y, w=110, h=140, lines=4, color=TEAL, z=3, title=None, written=1.0,
             fold=True, line_labels=None, line_size=10):
    rbox(ax, x, y, w, h, "white", ec=DGRAY, lw=1.6, r=4, z=z)
    if fold:
        ax.add_patch(Polygon([(x + w - 22, y + h), (x + w, y + h - 22), (x + w - 22, y + h - 22)],
                             fc=LGRAY, ec=DGRAY, lw=1.2, zorder=z + 1))
    if title:
        text(ax, x + w / 2, y + h - 30, title, 11, color, "bold")
    nshow = written * lines
    for i in range(lines):
        frac = min(max(nshow - i, 0), 1)
        if frac <= 0:
            continue
        ly = y + h - 56 - i * 20
        if line_labels:
            s = line_labels[i]
            text(ax, x + 14, ly, s[: max(1, int(round(frac * len(s))))], line_size, DGRAY,
                 ha="left", family="DejaVu Sans Mono")
        else:
            ax.plot([x + 14, x + 14 + frac * (w - 28) * (0.95 if i % 2 == 0 else 0.7)], [ly, ly],
                    color=GRAY, lw=3, solid_capstyle="round", zorder=z + 1)


def magnifier(ax, x, y, r=28, color=DGRAY, z=8):
    ax.add_patch(Circle((x, y), r, fc="#CFEBF5", ec=color, lw=4, alpha=0.75, zorder=z))
    ax.plot([x + r * 0.7, x + r * 1.7], [y - r * 0.7, y - r * 1.7], color=color, lw=7,
            solid_capstyle="round", zorder=z)


def stamp(ax, x, y, label, color, angle=-10, size=20, w=None, alpha=1.0, z=9):
    w = w or (len(label) * size * 0.75 + 40)
    h = size * 2.4
    p = FancyBboxPatch((x - w / 2, y - h / 2), w, h, boxstyle="round,pad=0,rounding_size=8",
                       fc="white", ec=color, lw=4, alpha=alpha, zorder=z)
    tr = mtransforms.Affine2D().rotate_deg_around(x, y, angle) + ax.transData
    p.set_transform(tr)
    ax.add_patch(p)
    text(ax, x, y, label, size, color, "bold", rotation=angle, alpha=alpha, z=z + 1)


def check(ax, x, y, s=18, color=GREEN, lw=5, z=8):
    ax.plot([x - s * 0.5, x - s * 0.1, x + s * 0.6], [y, y - s * 0.45, y + s * 0.5], color=color,
            lw=lw, solid_capstyle="round", solid_joinstyle="round", zorder=z)


def cross(ax, x, y, s=16, color=RED, lw=5, z=8):
    ax.plot([x - s / 2, x + s / 2], [y - s / 2, y + s / 2], color=color, lw=lw,
            solid_capstyle="round", zorder=z)
    ax.plot([x - s / 2, x + s / 2], [y + s / 2, y - s / 2], color=color, lw=lw,
            solid_capstyle="round", zorder=z)


def coin_stack(ax, x, y, n, color=GOLD, w=46, h=11, z=4):
    for i in range(int(n)):
        ax.add_patch(Ellipse((x, y + i * h * 0.75), w, h, fc=color, ec="#9C7A0C", lw=1.2,
                             zorder=z + i))
    if n - int(n) > 0:
        ax.add_patch(Ellipse((x, y + int(n) * h * 0.75), w, h, fc=color, ec="#9C7A0C", lw=1.2,
                             alpha=n - int(n), zorder=z + int(n)))


def stopwatch(ax, x, y, r=48, frac=0.0, color=DGRAY, face="white", z=5, accent=MAG):
    ax.add_patch(Rectangle((x - 9, y + r), 18, 12, fc=color, zorder=z))
    ax.add_patch(Rectangle((x - 5, y + r + 12), 10, 8, fc=color, zorder=z))
    ax.add_patch(Circle((x, y), r, fc=face, ec=color, lw=5, zorder=z))
    for k in range(12):
        a = np.pi / 2 - k * np.pi / 6
        ax.plot([x + np.cos(a) * r * 0.82, x + np.cos(a) * r * 0.92],
                [y + np.sin(a) * r * 0.82, y + np.sin(a) * r * 0.92], color=color, lw=2, zorder=z + 1)
    if frac > 0:
        ax.add_patch(Wedge((x, y), r * 0.78, 90 - 360 * frac, 90, fc=accent, alpha=0.25, zorder=z + 1))
    a = np.pi / 2 - 2 * np.pi * frac
    ax.plot([x, x + np.cos(a) * r * 0.75], [y, y + np.sin(a) * r * 0.75], color=accent, lw=4,
            solid_capstyle="round", zorder=z + 2)
    ax.add_patch(Circle((x, y), 4, fc=color, zorder=z + 3))


def gauge(ax, x, y, r=90, value=0.0, zones=((0, .6, RED), (.6, .85, ORANGE), (.85, 1.0, GREEN)),
          z=5):
    for lo, hi, c in zones:
        ax.add_patch(Wedge((x, y), r, 180 - hi * 180, 180 - lo * 180, width=r * 0.3, fc=c,
                           ec="white", lw=2, alpha=0.9, zorder=z))
    a = np.pi * (1 - value)
    ax.plot([x, x + np.cos(a) * r * 0.92], [y, y + np.sin(a) * r * 0.92], color=DGRAY, lw=5,
            solid_capstyle="round", zorder=z + 2)
    ax.add_patch(Circle((x, y), r * 0.09, fc=DGRAY, zorder=z + 3))


def building(ax, x, y, w=120, h=150, color=TEAL, label=None, z=3, floors=4):
    ax.add_patch(Rectangle((x, y), w, h, fc=color, ec="none", zorder=z))
    for f in range(floors):
        for c in range(3):
            ax.add_patch(Rectangle((x + w * (0.12 + 0.3 * c), y + h * (0.1 + 0.22 * f)),
                                   w * 0.16, h * 0.12, fc="white", alpha=0.85, ec="none", zorder=z + 1))
    if label:
        text(ax, x + w / 2, y + h + 16, label, 13, color, "bold")


def handshake(ax, x, y, s=1.0, close=1.0, z=6, left=TEAL, right=ORANGE):
    """Two forearms coming together; close in [0,1]."""
    gap = (1 - close) * 90 * s
    ax.plot([x - 170 * s, x - 40 * s - gap], [y - 25 * s, y], color=left, lw=26 * s,
            solid_capstyle="round", zorder=z)
    ax.add_patch(Circle((x - 32 * s - gap, y), 24 * s, fc=SKIN, ec="none", zorder=z + 1))
    ax.plot([x + 170 * s, x + 40 * s + gap], [y - 25 * s, y], color=right, lw=26 * s,
            solid_capstyle="round", zorder=z)
    ax.add_patch(Circle((x + 32 * s + gap, y), 24 * s, fc=SKIN, ec="none", zorder=z + 1))
    if close >= 0.99:
        for k in range(3):
            ax.plot([x - 10 * s, x + 10 * s], [y + 8 * s - 9 * k * s] * 2, color="#D9A070",
                    lw=2.5 * s, zorder=z + 2)


def bell(xs, mu, sd):
    return np.exp(-0.5 * ((xs - mu) / sd) ** 2)


def speech(ax, x, y, w, h, s, color=LGRAY, tc=DGRAY, size=12, tail="left", z=6, alpha=1.0):
    rbox(ax, x, y, w, h, color, r=10, z=z, alpha=alpha)
    tx = x + (20 if tail == "left" else w - 20)
    ax.add_patch(Polygon([(tx - 8, y + 1), (tx + 8, y + 1), (tx + (-6 if tail == "left" else 6), y - 14)],
                         fc=color, ec="none", zorder=z, alpha=alpha))
    text(ax, x + w / 2, y + h / 2, s, size, tc, "bold", alpha=alpha, z=z + 2)
