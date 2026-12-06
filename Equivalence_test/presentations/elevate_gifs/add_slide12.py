"""Insert the resource-saving slide (saving.gif) after the flowchart slide in the GIF deck."""
import copy
from pptx import Presentation
from pptx.util import Inches, Pt
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN

DECK = r"Z:\Initiatives\2026\Equivalence_test\EAC Calibration - elevate - gif.pptx"
prs = Presentation(DECK)
slides = list(prs.slides)
if any(s.shapes.title is not None and s.shapes.title.text.startswith("Business example 2") for s in slides):
    raise SystemExit("slide already present")
layout = [l for l in prs.slide_layouts if l.name == "Title Only"][0]
ref = slides[10]                       # flowchart slide: copy its title formatting
s = prs.slides.add_slide(layout)
# move to position 12 (index 11)
lst = prs.slides._sldIdLst
el = lst[-1]; lst.remove(el); lst.insert(11, el)

t = s.shapes.title
rt = ref.shapes.title
t.left, t.top, t.width, t.height = rt.left, rt.top, rt.width, rt.height
t.text_frame.text = "Business example 2: resource saving on a real qualification study"
rr = rt.text_frame.paragraphs[0].runs[0]
r = t.text_frame.paragraphs[0].runs[0]
r.font.size = rr.font.size; r.font.bold = rr.font.bold
if rr.font.color and rr.font.color.type is not None:
    r.font.color.rgb = rr.font.color.rgb

W_IN = 10.9
pic = s.shapes.add_picture("saving.gif", Inches(1.2), Inches(1.15), width=Inches(W_IN))
cap = s.shapes.add_textbox(Inches(1.2), Inches(6.5), Inches(W_IN), Inches(0.35))
cap.name = "gif caption"
p = cap.text_frame.paragraphs[0]
run = p.add_run()
run.text = ("Animated: ViCell XR → ViCell BLU qualification (memo 26-0084). Five of the 17 TOSTs are replayed on a reduced design that keeps both operators, "
            "stays ≤ 16 measurements per instrument type and ≥ 80% power; every pick reproduces the verdict, 62% fewer measurements.")
run.font.size = Pt(10); run.font.italic = True; run.font.color.rgb = RGBColor(0x8C, 0x85, 0x85)
cap.text_frame.word_wrap = True

s.notes_slide.notes_text_frame.text = (
    "Source: 26-0084 Equivalence study for ViCell BLU qualification, draft 3 (XR = incumbent/pre, Blu = new/post). "
    "Reduced designs were searched over samples per unit, instruments per technology and (for pooled tests) passages, always keeping both operator/vessel replicates, "
    "n <= 16 per technology and TOST power >= 0.80 at zero shift with the Method A margin (1.43 sd_XR). A design qualifies only if every possible pick reproduces the full-study verdict. "
    "iECR / max GZR / max PR simulated with the app engine at each test's own SDs (4,000 replicates x 15 shifts over 0-4 sd). "
    "Rows: VCD P3-P5 D3 36/24 -> 12/8; VCD P6 D3 18/12 -> 12/6; VCD P10 D6 18/12 -> 6/12; Viability P3-P6 D3 54/36 -> 12/8; Viability P8 D4 (the one failure) 18/12 -> 8/8. Total 240 -> 92 (-62%).")
prs.save(DECK)
print("saved; slides:", len(prs.slides), "pic h in:", pic.height / 914400)
