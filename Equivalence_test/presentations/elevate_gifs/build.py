"""Rebuild 'EAC Calibration - elevate.pptx' into the 10-content-page GIF-driven deck."""
import copy, os, sys
from pptx import Presentation
from pptx.util import Inches, Pt, Emu
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN, MSO_ANCHOR
from pptx.enum.shapes import MSO_SHAPE
from pptx.oxml.ns import qn

SRC = r"Z:\Initiatives\2026\Equivalence_test\EAC Calibration - elevate.pptx"
OUT = sys.argv[1] if len(sys.argv) > 1 else r"Z:\Initiatives\2026\Equivalence_test\EAC Calibration - elevate (gif).pptx"
MEDIA = os.path.abspath("../unpacked/ppt/media")
MAG, DGRAY, GRAY, TEAL, ORANGE, RED, PURPLE, GREEN = ("BE2BBB", "595454", "8C8585", "0E6E8C", "ED7D31", "C0392B", "8E2A8B", "2E8B57")

prs = Presentation(SRC)
slides = list(prs.slides)
L_TITLE_ONLY = [l for l in prs.slide_layouts if l.name == "Title Only"][0]


def rgb(h):
    return RGBColor.from_string(h)


def set_title(slide, txt):
    t = slide.shapes.title
    p = t.text_frame.paragraphs[0]
    runs = p.runs
    if runs:
        runs[0].text = txt
        for r in runs[1:]:
            r._r.getparent().remove(r._r)
    else:
        p.text = txt
    for extra in t.text_frame.paragraphs[1:]:
        extra._p.getparent().remove(extra._p)


def remove_pictures(slide, also_textboxes=False):
    for sh in list(slide.shapes):
        if sh.shape_type == 13 or (also_textboxes and sh.shape_type == 17):
            sh._element.getparent().remove(sh._element)


def pic(slide, name, x, y, w=None, h=None, path=None):
    p = path or os.path.join(MEDIA, name)
    kw = {}
    if w is not None:
        kw["width"] = Inches(w)
    if h is not None:
        kw["height"] = Inches(h)
    return slide.shapes.add_picture(p, Inches(x), Inches(y), **kw)


def gif(slide, path, x, y, w):
    return slide.shapes.add_picture(path, Inches(x), Inches(y), width=Inches(w))


def textbox(slide, x, y, w, h, paras, size=12, color=DGRAY, anchor=MSO_ANCHOR.TOP, name=None, margin=0.05):
    """paras: list of (text | [(run, {bold, color, size, sup})], opts)."""
    tb = slide.shapes.add_textbox(Inches(x), Inches(y), Inches(w), Inches(h))
    if name:
        tb.name = name
    tf = tb.text_frame
    tf.word_wrap = True
    tf.vertical_anchor = anchor
    for m in ("margin_left", "margin_right", "margin_top", "margin_bottom"):
        setattr(tf, m, Inches(margin))
    first = True
    for item in paras:
        if isinstance(item, tuple):
            content, opts = item
        else:
            content, opts = item, {}
        p = tf.paragraphs[0] if first else tf.add_paragraph()
        first = False
        p.alignment = opts.get("align", PP_ALIGN.LEFT)
        if "space_after" in opts:
            p.space_after = Pt(opts["space_after"])
        if "space_before" in opts:
            p.space_before = Pt(opts["space_before"])
        if opts.get("bullet"):
            pPr = p._p.get_or_add_pPr()
            pPr.set("marL", str(int(Inches(0.22))))
            pPr.set("indent", str(int(-Inches(0.22))))
            bu = pPr.makeelement(qn("a:buChar"), {"char": "•"})
            pPr.append(bu)
        runs = content if isinstance(content, list) else [(content, {})]
        for rt, ro in runs:
            r = p.add_run()
            r.text = rt
            r.font.size = Pt(ro.get("size", opts.get("size", size)))
            r.font.bold = ro.get("bold", opts.get("bold", False))
            r.font.italic = ro.get("italic", False)
            r.font.color.rgb = rgb(ro.get("color", opts.get("color", color)))
            if ro.get("sup"):
                r.font._element.set("baseline", "30000")
    return tb


def card(slide, x, y, w, h, fill="F6F3F1", line=None, name=None):
    s = slide.shapes.add_shape(MSO_SHAPE.ROUNDED_RECTANGLE, Inches(x), Inches(y), Inches(w), Inches(h))
    s.adjustments[0] = 0.06
    s.fill.solid()
    s.fill.fore_color.rgb = rgb(fill)
    if line:
        s.line.color.rgb = rgb(line)
        s.line.width = Pt(1.25)
    else:
        s.line.fill.background()
    s.shadow.inherit = False
    s.text_frame.text = ""
    if name:
        s.name = name
    return s


# ---------------------------------------------------------------- slide 2: Objective
s2 = slides[1]
set_title(s2, "Objective")
body = [sh for sh in s2.placeholders if sh.placeholder_format.type == 7][0]
body.left, body.top, body.width, body.height = Inches(0.4), Inches(1.35), Inches(6.1), Inches(3.9)
tf = body.text_frame
tf.word_wrap = True
for extra in tf.paragraphs[1:]:
    extra._p.getparent().remove(extra._p)
p0 = tf.paragraphs[0]
for r in list(p0.runs):
    r._r.getparent().remove(r._r)
p0.text = ""


def body_para(p, runs, space_after=10):
    p.space_after = Pt(space_after)
    for rt, ro in runs:
        r = p.add_run()
        r.text = rt
        r.font.size = Pt(15)
        r.font.bold = ro.get("bold", False)
        r.font.color.rgb = rgb(ro.get("color", DGRAY))
        if ro.get("sup"):
            r.font._element.set("baseline", "30000")


body_para(p0, [("Pharmaceutical manufacturing process changes ", {}),
               ("need to be assessed for equivalence", {"bold": True, "color": MAG}),
               (" between the pre- and post-change processes via the two one-sided tests (TOST) procedure with a ", {}),
               ("pre-specified margin", {"bold": True}), (".", {})])
p1 = tf.add_paragraph()
body_para(p1, [("Regulators (ICH Q5E", {}), ("1", {"sup": True}), (", FDA", {}), ("2", {"sup": True}),
               (") require proof that a process change has not impacted product quality. ", {}),
               ("The verdict rests entirely on the margin chosen: ", {"bold": True}),
               ("too wide risks missing a real shift", {"bold": True, "color": RED}), ("; ", {}),
               ("too narrow rejects a good process", {"bold": True, "color": ORANGE}), (".", {})])
# objective callout
card(s2, 0.4, 4.85, 6.1, 1.35, fill="FBE9FA", line=MAG, name="Objective callout")
textbox(s2, 0.55, 4.95, 5.8, 1.15,
        [([("Objective", {"bold": True, "color": MAG, "size": 15})], {"space_after": 3}),
         ("Score any candidate margin for coherence — before it is written into a comparability protocol.", {"size": 14, "bold": True})],
        anchor=MSO_ANCHOR.MIDDLE, name="Objective text")
gif(s2, "objective.gif", 6.75, 1.3, 6.2)   # 1100x600 -> 6.2 x 3.38
textbox(s2, 6.75, 4.8, 6.2, 0.3, [("Animated: the same two processes judged with a margin that is too wide, too narrow, then coherent.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")
textbox(s2, 0.4, 6.6, 12.5, 0.4,
        [([("1 ", {"sup": True}), ("ICH Q5E, Comparability of Biotechnological/Biological Products Subject to Changes in their Manufacturing Process (2005).   ", {}),
           ("2 ", {"sup": True}), ("FDA Guidance for Industry: Comparability Protocols for Postapproval Changes to the CMC Information in an NDA, ANDA, or BLA (2022).", {})], {"size": 9, "color": GRAY})],
        name="footnotes")

# ---------------------------------------------------------------- new slide 3: Business use cases
s3 = prs.slides.add_slide(L_TITLE_ONLY)
set_title(s3, "Business use cases")
USE = [("Regulatory defensibility", "uc1.gif", TEAL,
        "A data-driven margin, not a picked-to-fit number, holds up under audit and avoids remediation or resubmission."),
       ("Resource cost savings", "uc2.gif", RED,
        "Computing the needed sample size and setting monitoring limits before a change starts avoids repeating a study."),
       ("Internal decision speed", "uc3.gif", MAG,
        "An in-app check shows the cost of a proposed margin relative to the calibrated optimum, turning a subjective debate into a two-minute “look at a number”."),
       ("Cleaner vendor / CMO agreements", "uc4.gif", ORANGE,
        "Pre-agreeing a margin and its expected performance before qualification runs removes ambiguity about what counts as a “pass”.")]
cw, ch = 6.15, 2.6
for i, (ttl, g, col, desc) in enumerate(USE):
    x = 0.4 + (i % 2) * (cw + 0.23)
    y = 1.3 + (i // 2) * (ch + 0.2)
    card(s3, x, y, cw, ch, fill="F6F3F1", name=f"uc card {i+1}")
    gif(s3, g, x + 0.12, y + 0.2, 3.6)       # 560x340 -> 3.6 x 2.19
    textbox(s3, x + 3.85, y + 0.22, cw - 4.0, 0.7, [(ttl, {"bold": True, "color": col, "size": 14})], anchor=MSO_ANCHOR.TOP, name=f"uc title {i+1}")
    textbox(s3, x + 3.85, y + 0.92, cw - 4.0, 1.6, [(desc, {"size": 11.5})], name=f"uc text {i+1}")
# move the new slide to position 3
sldIdLst = prs.slides._sldIdLst
ids = list(sldIdLst)
new_id = ids[-1]
sldIdLst.remove(new_id)
sldIdLst.insert(2, new_id)

# ---------------------------------------------------------------- old slide 5: Monte Carlo design
s5 = slides[4]
set_title(s5, "Monte Carlo study: 10,368 scenarios")
remove_pictures(s5)
gif(s5, "design.gif", 0.4, 1.3, 7.7)        # 1000x560 -> 7.7 x 4.31
pic(s5, "image9.png", 8.35, 1.3, w=4.6)      # Table 2 grid
pic(s5, "image8.png", 8.35, 2.75, w=4.6)     # prespecified defaults
textbox(s5, 8.35, 3.75, 4.6, 2.6,
        [([("For every scenario and method", {"bold": True, "color": MAG})], {"space_after": 4}),
         ("draw pre- and post-change samples, run TOST and the t-test, and count the four zones", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("repeat over 20 true shifts δ to trace ECR, GZR and PR curves", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("integrate ECR over δ to score the margin with one number, iECR", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("the prespecified settings above are the starting point; tuning comes later", {"bullet": True, "size": 11.5})],
        name="design notes")
textbox(s5, 0.4, 5.7, 7.7, 0.4, [("Animated: the six factors multiply out, infeasible cells are removed, and the simulation volume builds up.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")

# ---------------------------------------------------------------- old slide 6: baseline OC
s6 = slides[5]
set_title(s6, "Baseline scenario: operating characteristics")
remove_pictures(s6, also_textboxes=True)
gif(s6, "oc.gif", 0.4, 1.15, 8.1)          # 1100x600 -> 8.1 x 4.42
textbox(s6, 0.4, 5.62, 8.1, 0.4, [("Animated: the post-change process drifts; each margin's verdict pattern and ECR(δ) curve build up, giving the baseline ranking D > A > C > B.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")
pic(s6, "image13.png", 8.7, 1.15, w=4.3)     # baseline settings
pic(s6, "image15.png", 8.7, 2.1, w=4.3)      # baseline table
textbox(s6, 8.7, 3.05, 4.3, 0.3, [("Baseline is one of the 10,368 factorial scenarios, used for illustration", {"size": 9.5, "color": GRAY, "italic": True})], name="note")
pic(s6, "image17.png", 8.7, 3.45, w=4.3)     # TOST pass prob + D-test power
textbox(s6, 8.7, 5.8, 4.3, 0.6, [("Each margin fixes where P(TOST pass | δ) drops; the t-test power curve is common to all four. Where the two disagree, ECR dips.", {"size": 10, "color": DGRAY})], name="oc note")

# ---------------------------------------------------------------- old slide 7: results across grid
s7 = slides[6]
set_title(s7, "Results across the full grid")
remove_pictures(s7)
gif(s7, "results.gif", 0.4, 1.2, 5.3)       # 620x430 -> 5.3 x 3.68
textbox(s7, 0.4, 4.95, 5.3, 0.4, [("Animated: Table 5 means with ±1 sd whiskers across scenarios.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")
pic(s7, "image12.png", 0.9, 5.2, h=1.65)     # violin
textbox(s7, 3.5, 5.3, 2.2, 1.4, [("iECR spread per method: A is tight near 1, D has the longest tail", {"size": 10.5, "color": DGRAY})], name="violin note")
pic(s7, "image18.png", 6.0, 1.2, w=6.9)      # Figure 5 sensitivity
pic(s7, "image16.png", 6.0, 4.3, w=3.3)      # Table 3: min sample size
textbox(s7, 9.5, 4.3, 3.4, 2.2,
        [([("Factor sensitivity", {"bold": True, "color": MAG})], {"space_after": 3}),
         ("A leads at every sample size; C overtakes only when σ_post/σ_pre ≳ 1.5", {"bullet": True, "size": 11, "space_after": 3}),
         ("the margin also fixes the sample size a study needs (Table 3): D's narrow margin needs 20–25 per group", {"bullet": True, "size": 11})],
        name="sensitivity notes")

# ---------------------------------------------------------------- old slide 8: delete (factor sensitivity merged into results)
# ---------------------------------------------------------------- old slide 9: tuning I (existing gif)
s9 = slides[8]
set_title(s9, "Tuning: a margin can be too wide or too narrow")
remove_pictures(s9)
pic(s9, "image19.gif", 0.4, 1.15, w=8.1)     # existing optimisation gif
textbox(s9, 0.4, 5.62, 8.1, 0.4, [("Animated: shrinking one candidate margin; iECR rises, peaks at an interior optimum, then falls.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")
pic(s9, "image20.png", 8.7, 1.25, w=4.3)     # stage 1 grid
textbox(s9, 8.7, 2.75, 4.3, 3.6,
        [([("Two-stage sweep per method", {"bold": True, "color": MAG})], {"space_after": 4}),
         ("Stage 1: coarse grid above, on a 162-scenario subset (n_pre ∈ {8, 20, 30}, every feasible n_post/n_pre, 18 μ/σ × S/σ combinations)", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("Stage 2: 15-point fine grid around the best coarse value", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("the tuning parameter that maximizes mean iECR is θ*; the prespecified defaults are then compared with θ*", {"bullet": True, "size": 11.5})],
        name="tuning notes")

# ---------------------------------------------------------------- old slide 10: tuning II (new gif + table)
s10 = slides[9]
set_title(s10, "Tuning parameter optimization: where each method peaks")
remove_pictures(s10)
gif(s10, "tuning.gif", 0.4, 1.15, 7.6)      # 940x600 -> 7.6 x 4.85
textbox(s10, 0.4, 6.05, 7.6, 0.4, [("Animated: the fine sweep reveals each curve; the star marks θ*, the dashed line the prespecified default.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")
pic(s10, "image21.png", 8.25, 1.25, w=4.7)   # Table 6
textbox(s10, 8.25, 2.6, 4.7, 3.9,
        [([("What tuning changes", {"bold": True, "color": MAG})], {"space_after": 4}),
         ("A's default λ = 1.5 already sits on its plateau (θ* = 1.43)", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("C gains the most: ES 1.5 → 1.0 lifts it to the top (0.93) by removing its over-wide margin", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("B and D stay below 0.85 even at their best setting: the metric separates methods, not just settings", {"bullet": True, "size": 11.5, "space_after": 3}),
         ("tuned ranking C > A > D > B; untuned ranking A > C > D > B", {"bullet": True, "size": 11.5})],
        name="tuning notes 2")

# ---------------------------------------------------------------- old slide 11: flowchart + business example
s11 = slides[10]
set_title(s11, "Decision flowchart and business example")
remove_pictures(s11, also_textboxes=True)
gif(s11, "flow.gif", 1.3, 1.2, 10.7)        # 1000x500 -> 10.7 x 5.35
textbox(s11, 1.3, 6.55, 10.7, 0.3, [("Animated: each attribute's scientific basis routes to a method; the table shows the flowchart's pick (*) against the user-defined margin.", {"size": 10, "color": GRAY, "italic": True})], name="gif caption")

# ---------------------------------------------------------------- delete old slide 8
ids = list(sldIdLst)
target = ids[8]   # after insertion: 0 title,1 obj,2 use cases,3 metric,4 methods,5 design,6 baseline,7 results,8 factor sensitivity
rId = target.get(qn("r:id"))
prs.part.drop_rel(rId)
sldIdLst.remove(target)

prs.save(OUT)
print("saved", OUT, "slides:", len(prs.slides))
