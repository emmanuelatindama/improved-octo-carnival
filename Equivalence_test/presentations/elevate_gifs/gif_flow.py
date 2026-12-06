"""Slide 10: walk the decision flowchart for the three business-example attributes."""
import numpy as np
from PIL import Image, ImageDraw, ImageFont
from cartoon import save_gif, SPEED

MEDIA = r"..\unpacked\ppt\media"
flow = Image.open(f"{MEDIA}\\image25.png").convert("RGB")      # 424 x 466
tab = Image.open(f"{MEDIA}\\image24.png").convert("RGB")       # 460 x 198
tab = tab.resize((int(460 * 1.12), int(198 * 1.12)), Image.LANCZOS)

W, H = 1000, 500
TX, TY = 20, 230
FX, FY = 560, 20
font_b = ImageFont.truetype("C:/Windows/Fonts/segoeuib.ttf", 20)
font_s = ImageFont.truetype("C:/Windows/Fonts/segoeui.ttf", 15)

# table rows (in the resized table): detect text bands
a = np.array(tab.convert("L"))
dark = (a < 140).sum(axis=1) > 3
bands, start = [], None
for y, v in enumerate(dark):
    if v and start is None:
        start = y
    if not v and start is not None:
        bands.append((start, y)); start = None
bands = [b for b in bands if b[1] - b[0] > 6]
# bands: header(2 lines) + 6 data rows. take the last 6.
rows = bands[-6:]
ATTR = [("Assay", (174, 141), "C", (0, 1), (152, 203), "#C0392B",
         "Assay: the team can state a meaningful effect size → Method C.  iECR 0.961 vs 0.557 for the user-defined margin."),
        ("Impurities", (174, 68), "D", (2, 3), (9, 60), "#8E2A8B",
         "Impurities: the question is capability against spec → Method D.  Both margins coherent (0.971 vs 0.977)."),
        ("Water", (178, 96), "A", (4, 5), (82, 130), "#0E6E8C",
         "Water: no dominant purpose, scale to variability → Method A.  iECR 0.934 vs 0.663 for the user-defined margin.")]


def frame(step, sub):
    im = Image.new("RGB", (W, H), "white")
    im.paste(tab, (TX, TY)); im.paste(flow, (FX, FY))
    d0 = ImageDraw.Draw(im)
    d = ImageDraw.Draw(im, "RGBA")
    d.text((20, 18), "Decision flowchart applied to the business example", font=font_b, fill="#595454")
    d.text((20, 200), "Business example (* = method the flowchart selects)", font=font_s, fill="#595454")
    if step is None:
        return im
    name, basis, M, (r0, r1), (by0, by1), col, cap = ATTR[step]
    rgba = tuple(int(col.lstrip("#")[i:i + 2], 16) for i in (0, 2, 4))
    # table rows highlight
    y0 = TY + rows[r0][0] - 4; y1 = TY + rows[r1][1] + 4
    d.rounded_rectangle((TX + 4, y0, TX + tab.width - 4, y1), radius=6, fill=rgba + (45,), outline=rgba + (255,), width=3)
    if sub >= 1:
        # branch box
        d.rounded_rectangle((FX + 208, FY + by0 - 3, FX + 402, FY + by1 + 3), radius=6, outline=rgba + (255,), width=4, fill=rgba + (35,))
        bx, byy = basis
        d.ellipse((FX + bx - 36, FY + byy - 12, FX + bx + 36, FY + byy + 12), outline=rgba + (255,), width=3)
    # caption
    d.rounded_rectangle((20, 60, 540, 190), radius=10, fill=(246, 243, 241, 255), outline=rgba + (255,), width=2)
    # wrap caption
    words = cap.split(); lines, cur = [], ""
    for w_ in words:
        test = (cur + " " + w_).strip()
        if d.textlength(test, font=font_s) > 495:
            lines.append(cur); cur = w_
        else:
            cur = test
    lines.append(cur)
    for i, ln in enumerate(lines):
        d.text((34, 74 + i * 24), ln, font=font_s, fill="#333333")
    return im


frames, durs = [], []
frames.append(frame(None, 0)); durs.append(1200)
for step in range(3):
    frames.append(frame(step, 0)); durs.append(900)
    frames.append(frame(step, 1)); durs.append(2600)
durs = [x * SPEED for x in durs]
pal = [f.quantize(colors=255, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE) for f in frames]
pal[0].save("flow.gif", save_all=True, append_images=pal[1:], duration=durs, loop=0, disposal=1)
frames[2].save("flow_f2.png"); frames[6].save("flow_last.png")
print("rows", rows)
