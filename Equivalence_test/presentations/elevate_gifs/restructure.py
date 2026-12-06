"""Insert the teaser slide after 'Business use cases' and put the ViCell saving example before the flowchart example."""
from pptx import Presentation
from pptx.util import Inches, Pt
from pptx.dml.color import RGBColor

DECK = r"Z:\Initiatives\2026\Equivalence_test\EAC Calibration - elevate - gif.pptx"
prs = Presentation(DECK)
titles = [s.shapes.title.text if s.shapes.title is not None else "" for s in prs.slides]
assert titles[2] == "Business use cases", titles[2]
if any(t.startswith("A real study") for t in titles):
    raise SystemExit("teaser already present")

layout = [l for l in prs.slide_layouts if l.name == "Title Only"][0]
ref = prs.slides[10]
s = prs.slides.add_slide(layout)
lst = prs.slides._sldIdLst
el = lst[-1]; lst.remove(el); lst.insert(3, el)          # new slide 4

t, rt = s.shapes.title, ref.shapes.title
t.left, t.top, t.width, t.height = rt.left, rt.top, rt.width, rt.height
t.text_frame.text = "A real study, as it was reported"
rr = rt.text_frame.paragraphs[0].runs[0]; r = t.text_frame.paragraphs[0].runs[0]
r.font.size = rr.font.size; r.font.bold = rr.font.bold
if rr.font.color and rr.font.color.type is not None:
    r.font.color.rgb = rr.font.color.rgb
s.shapes.add_picture("teaser.gif", Inches(1.2), Inches(1.12), width=Inches(10.9))
cap = s.shapes.add_textbox(Inches(1.2), Inches(6.48), Inches(10.9), Inches(0.35)); cap.name = "gif caption"
run = cap.text_frame.paragraphs[0].add_run()
run.text = ("Animated: five of the 17 TOSTs from the ViCell BLU qualification memo (26-0084), with the 3·SD margin used in the report; "
            "the question is answered by the two business examples after the tuning slides.")
run.font.size = Pt(10); run.font.italic = True; run.font.color.rgb = RGBColor(0x8C, 0x85, 0x85)
cap.text_frame.word_wrap = True
s.notes_slide.notes_text_frame.text = (
    "Teaser. Numbers are copied from memo 26-0084 draft 3 (Tables 2, 3, 5, 6, 7, 8): n, mean, SD per instrument, EAC = 3 SD of XR, "
    "difference Blu - XR with 90% CI, JMP TOST verdict. 240 measurements for these five tests. The two 'Business example' slides answer the question: "
    "(1) resource saving on this very study, (2) method selection by flowchart on assay / impurities / water.")

# now slides: ..., 11 = flowchart (index 11), 12 = saving (index 12) -> swap so saving comes first
titles = [sl.shapes.title.text if sl.shapes.title is not None else "" for sl in prs.slides]
i_flow = titles.index("Decision flowchart and business example")
i_save = [i for i, tt in enumerate(titles) if tt.startswith("Business example 2: resource saving")][0]
assert i_save == i_flow + 1, (i_flow, i_save)
el = lst[i_save]; lst.remove(el); lst.insert(i_flow, el)

sv = prs.slides[i_flow]; fl = prs.slides[i_flow + 1]
sv.shapes.title.text_frame.paragraphs[0].runs[0].text = "Business example 1: resource saving"
fl.shapes.title.text_frame.paragraphs[0].runs[0].text = "Business example 2: decision flowchart"
for sh in fl.shapes:
    if sh.name == "gif caption":
        sh.text_frame.paragraphs[0].runs[0].text = ("Animated: a second comparability dataset (assay, impurities, water); each attribute's scientific basis routes to a method, "
                                                    "and the table shows the flowchart's pick (*) against the user-defined margin.")
prs.save(DECK)
print([sl.shapes.title.text[:40] if sl.shapes.title is not None else "-" for sl in prs.slides])
