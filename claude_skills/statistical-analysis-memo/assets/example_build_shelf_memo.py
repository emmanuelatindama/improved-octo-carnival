# -*- coding: utf-8 -*-
"""Build the 26-0184 / 26-0185 shelf-life memos from the 26-0119 / 26-0120 draft3 parents + headless stability_app / simdisso results.
Usage: py build_shelf_memo.py 0184|0185
"""
import sys, os, re, copy, glob
import pandas as pd, docx
from docx.shared import Emu, Pt
from docx.oxml.ns import qn
from docx.oxml import OxmlElement
from docx.text.paragraph import Paragraph
from docx.enum.text import WD_COLOR_INDEX
sys.stdout.reconfigure(encoding='utf-8', errors='replace')

STUDY = sys.argv[1]
SP = r"C:\Users\atindame\AppData\Local\Temp\claude\Z--Projects-by-Product-Admilparant-LPA-1-2026\a9c84106-87b5-4924-9ab4-a2ae5c70d9d2\scratchpad"
BASE = os.path.join(SP, f"p{STUDY}"); OUT = os.path.join(BASE, "out")
AUTHOR = "Atindama, Emmanuel"

CFG = {
 "0184": dict(parent_id="26-0119", study_id="26-0184", process="batch",
    folder=r"26-0184 LPA-1 (DP) Shelf-life - Batch Process, 12M",
    strengths=["10-mg", "60-mg", "120-mg"], pkgs=[("Blister", "Blister", "blister"), ("Bottle", "Bottle", "bottle")],
    dose_levels=["10-DU", "60-DU"], dose_col="Dosage", pkg_col="Package", assay_col="Assay",
    pool_dose_col="p(Time x Dosage)", pool_dose_name="Dosage", diss_set="all_containers", n_lots="9",
    pkg_strength=None, out_name="GPS_MST_Statistics_Memo_2026_LPA_26-0184_Shelf-Life_Determination_Batch_Process_12M_draft1"),
 "0185": dict(parent_id="26-0120", study_id="26-0185", process="continuous",
    folder=r"26-0185 LPA-1 (DP) Shelf-life - Continuous Process, 12M",
    strengths=["60-mg", "120-mg"], pkgs=[("PVC/Aclar-Clear-Blister", "Blister (PVC/Aclar)", "blister"), ("95-cc-HDPE-Bottle", "Bottle (HDPE)", "bottle")],
    dose_levels=["10-Dosage-Unit", "60-Dosage-Unit"], dose_col="Column3", pkg_col="Container", assay_col="Assay-(Drug-Product)",
    pool_dose_col="p(Time x Column3)", pool_dose_name="Dosage", diss_set="excl_AMSKY", n_lots="6",
    pkg_strength="60mg and 120mg", out_name="GPS_MST_Statistics_Memo_2026_LPA_26-0185_Shelf-Life_Determination_Continuous_Process_12M_draft1"),
}[STUDY]
CONDS = [("25C/60%RH", "25\u00b0C/60%RH"), ("30C/75%RH", "30\u00b0C/75%RH")]
ATTRS = [("assay", "Assay %", "two.sided", 1, "90.0", "110.0"), ("impurity", "Impurities %", "upper", 2, "-", "1.5"), ("kf", "Karl-Fischer (WC) %", "upper", 2, "-", "6.0")]

def smg(s): return s.replace("-mg", "mg")
def sct(s): return "10ct" if s.startswith("10") else "60ct"
def pretty_unit(u):
    u = re.sub(r"(\d+)-Dosage-Unit|(\d+)-DU", lambda m: (m.group(1) or m.group(2)) + "ct", u)
    return u.replace("-mg", "mg")
ALL_STR = ", ".join(smg(s) for s in CFG["strengths"][:-1]) + " & " + smg(CFG["strengths"][-1])
ALL_DOSE = "10ct & 60ct"

d = docx.Document(os.path.join(BASE, "parent.docx"))
log, flags = [], []

# ------------------------------------------------------------------ generic helpers
def set_para_text(p, text):
    runs = p.runs
    if not runs: p.add_run(text); return
    runs[0].text = text
    for r in runs[1:]: r.text = ''
def set_cell(cell, text):
    paras = cell.paragraphs; set_para_text(paras[0], text)
    for extra in paras[1:]: extra._p.getparent().remove(extra._p)
def tc_set_text(tc, text):
    """set text of a raw w:tc keeping first paragraph/run formatting"""
    ps = tc.findall(qn('w:p'))
    for extra in ps[1:]: tc.remove(extra)
    p = ps[0]
    for dr in p.findall('.//' + qn('w:drawing')): dr.getparent().getparent().remove(dr.getparent())
    runs = [r for r in p.findall(qn('w:r'))]
    if not runs:
        r = OxmlElement('w:r'); p.append(r); runs = [r]
    for r in runs[1:]: p.remove(r)
    r = runs[0]
    for t in r.findall(qn('w:t')): r.remove(t)
    for br in r.findall(qn('w:br')): r.remove(br)
    t = OxmlElement('w:t'); t.set(qn('xml:space'), 'preserve'); t.text = text; r.append(t)
def tc_pr(tc):
    tcPr = tc.find(qn('w:tcPr'))
    if tcPr is None: tcPr = OxmlElement('w:tcPr'); tc.insert(0, tcPr)
    return tcPr
def set_vmerge(tc, mode):
    tcPr = tc_pr(tc)
    for vm in tcPr.findall(qn('w:vMerge')): tcPr.remove(vm)
    if mode:
        vm = OxmlElement('w:vMerge')
        if mode == 'restart': vm.set(qn('w:val'), 'restart')
        # order: tcW, gridSpan, vMerge ... insert after gridSpan/tcW
        anchor = tcPr.find(qn('w:gridSpan')) or tcPr.find(qn('w:tcW'))
        if anchor is not None: anchor.addnext(vm)
        else: tcPr.insert(0, vm)
def set_gridspan(tc, n, width):
    tcPr = tc_pr(tc)
    for g in tcPr.findall(qn('w:gridSpan')): tcPr.remove(g)
    if n > 1:
        g = OxmlElement('w:gridSpan'); g.set(qn('w:val'), str(n))
        tw = tcPr.find(qn('w:tcW'))
        if tw is not None: tw.addnext(g)
        else: tcPr.insert(0, g)
    tw = tcPr.find(qn('w:tcW'))
    if tw is not None: tw.set(qn('w:w'), str(width)); tw.set(qn('w:type'), 'dxa')
def tc_width(tc):
    tw = tc_pr(tc).find(qn('w:tcW')); return int(tw.get(qn('w:w'))) if tw is not None else 2000
def strip_bookmarks(el):
    for tag in ('w:bookmarkStart', 'w:bookmarkEnd'):
        for b in list(el.iter(qn(tag))): b.getparent().remove(b)
def find_para(substr, style=None):
    for p in d.paragraphs:
        if substr in p.text and (style is None or p.style.name == style): return p
    raise ValueError("paragraph not found: " + substr)
def para_after_table(tbl_el):
    nxt = tbl_el.getnext()
    while nxt is not None and nxt.tag != qn('w:p'): nxt = nxt.getnext()
    return Paragraph(nxt, d._body) if nxt is not None else None
def insert_paragraph_after(p, text, bold=False, size=None):
    new_p = copy.deepcopy(p._p)
    for child in list(new_p):
        if child.tag != qn('w:pPr'): new_p.remove(child)
    p._p.addnext(new_p); np_ = Paragraph(new_p, p._parent); r = np_.add_run(text)
    src = [rr for rr in p.runs if rr.text.strip()]
    if src and src[0]._r.find(qn('w:rPr')) is not None: r._r.insert(0, copy.deepcopy(src[0]._r.find(qn('w:rPr'))))
    if bold: r.bold = True
    if size: r.font.size = Pt(size)
    return np_
def add_picture_to_tc(tc, path, width_twips):
    ps = tc.findall(qn('w:p'))
    for extra in ps[1:]: tc.remove(extra)
    p = ps[0]
    for r in p.findall(qn('w:r')): p.remove(r)
    para = Paragraph(p, d._body); run = para.add_run()
    run.add_picture(path, width=Emu(int(width_twips * 635 * 0.97)))   # 1 twip = 635 EMU

def flatten_ref_fields(p):
    """Replace every complex REF field in paragraph p by its cached result text (keeps SEQ fields intact)."""
    children = list(p._p); i = 0; n = 0
    def fld_type(el):
        if el.tag != qn('w:r'): return None
        fc = el.find(qn('w:fldChar')); return fc.get(qn('w:fldCharType')) if fc is not None else None
    while i < len(children):
        if fld_type(children[i]) == 'begin':
            j = i; depth = 0
            while True:
                ft = fld_type(children[j])
                if ft == 'begin': depth += 1
                elif ft == 'end':
                    depth -= 1
                    if depth == 0: break
                j += 1
            instr = "".join((t.text or "") for el in children[i:j + 1] for t in el.iter(qn('w:instrText')))
            if 'REF' in instr and 'SEQ' not in instr:
                # result text = runs after 'separate'
                sep = next((k for k in range(i, j + 1) if fld_type(children[k]) == 'separate'), None)
                res_runs = [el for el in children[sep + 1:j] if el.tag == qn('w:r')] if sep is not None else []
                text = "".join((t.text or "") for el in res_runs for t in el.iter(qn('w:t')))
                rpr = None
                for el in res_runs:
                    if el.find(qn('w:rPr')) is not None: rpr = copy.deepcopy(el.find(qn('w:rPr'))); break
                new_r = OxmlElement('w:r')
                if rpr is not None: new_r.append(rpr)
                t = OxmlElement('w:t'); t.set(qn('xml:space'), 'preserve'); t.text = text; new_r.append(t)
                children[i].addprevious(new_r)
                for el in children[i:j + 1]: p._p.remove(el)
                n += 1
                children = list(p._p); i = 0; continue
            i = j + 1
        else: i += 1
    return n

def remove_all_comments():
    body = d.element.body; n = 0
    for tag in ('w:commentRangeStart', 'w:commentRangeEnd'):
        for el in list(body.iter(qn(tag))): el.getparent().remove(el); n += 1
    for cr in list(body.iter(qn('w:commentReference'))):
        r = cr.getparent(); r.getparent().remove(r)
    try:
        cpart = d.part.part_related_by(docx.opc.constants.RELATIONSHIP_TYPE.COMMENTS)
        for c in list(cpart.element): cpart.element.remove(c)
    except Exception as e:
        print("comments part:", e)
    return n

# ------------------------------------------------------------------ inputs
stab = {t: pd.read_csv(os.path.join(OUT, f"stab_summary_{t}.csv")) for t, *_ in ATTRS}
pool = {t: pd.read_csv(os.path.join(OUT, f"pool_summary_{t}.csv")) for t, *_ in ATTRS}
diss = pd.read_csv(os.path.join(OUT, "dissolution_results.csv")); diss = diss[diss["set"] == CFG["diss_set"]]
raw = pd.read_csv(os.path.join(BASE, "stability.csv"))

def fmt4(x): return f"{x:.4f}"
def fmtp(x): return "<.0001" if x < 0.0001 else f"{x:.4f}"

def parse_group(g):
    parts = [s.strip() for s in g.split("|")]
    strength = next((p for p in parts[2:] if p.endswith("-mg")), None)
    dose = next((p for p in parts[2:] if p in CFG["dose_levels"]), None)
    return parts[0], parts[1], strength, dose

def groups_for(tag, cond, pkg):
    df = stab[tag]; rows = []
    for _, r in df.iterrows():
        c, p, s, dz = parse_group(r["analysis_group"])
        if c == cond and p == pkg: rows.append((s, dz, r))
    so = {s: i for i, s in enumerate(CFG["strengths"])}; do = {s: i for i, s in enumerate(CFG["dose_levels"])}
    rows.sort(key=lambda x: (so.get(x[0], -1) if x[0] else -1, do.get(x[1], -1) if x[1] else -1))
    return rows

def result_values(r, spec, dec):
    """-> [model, intercept, slope, se, p, rmse, ci_lo, ci_hi, est_lo, est_hi]"""
    if pd.isna(r["slope"]) or not isinstance(r["model_code"], str) or not r["model_code"]:
        return ["N/A"] * 6 + ["-", "N/A", "-", "N/A"]
    model = r["model_code"]
    if model == "SSSI" and isinstance(r["worst_batch"], str) and r["worst_batch"]: model += f" [{pretty_unit(r['worst_batch'])}]"
    sig = r["slope_p"] <= 0.05
    p = fmtp(r["slope_p"]) + ("" if sig else "**")
    ic = f"{r['intercept']:.{dec}f}"
    if sig: est_lo, est_hi = f"{r['value_shelf_lower']:.{dec}f}", f"{r['value_shelf_upper']:.{dec}f}"
    else:   est_lo = est_hi = ic + "**"
    ci_lo, ci_hi = fmt4(r["slope_CI_lower"]), fmt4(r["slope_CI_upper"])
    if spec == "upper": ci_lo, est_lo = "-", "-"
    return [model, ic, fmt4(r["slope"]), fmt4(r["slope_SE"]), p, fmt4(r["rmse"]), ci_lo, ci_hi, est_lo, est_hi]

# ------------------------------------------------------------------ 0. strip parent comments
n_c = remove_all_comments()
log.append(("Whole document", "3-4 reviewer comments from the parent", "removed", "—", "Parent (requestor) comments were addressed in this build; see 'How parent comments were addressed' below."))

# ------------------------------------------------------------------ 1. header
t0 = d.tables[0]
for p in t0.rows[7].cells[1].paragraphs:
    for t in p._p.iter(qn('w:t')):
        if t.text and CFG["parent_id"] in t.text: t.text = t.text.replace(CFG["parent_id"], CFG["study_id"])
if CFG["study_id"] not in t0.rows[7].cells[1].text:   # id split across runs -> rewrite the paragraph text
    for p in t0.rows[7].cells[1].paragraphs:
        if CFG["parent_id"] in p.text: set_para_text(p, p.text.replace(CFG["parent_id"], CFG["study_id"]))
assert CFG["study_id"] in t0.rows[7].cells[1].text, t0.rows[7].cells[1].text
log.append(("Memo header, SUBJECT", CFG["parent_id"], CFG["study_id"], "Study identifier", ""))
date_runs = [r for p in t0.rows[2].cells[1].paragraphs for r in p.runs if r.text.strip()]
for r in date_runs: r.font.highlight_color = WD_COLOR_INDEX.YELLOW
d.add_comment(date_runs, text=f"Date carried over from the {CFG['parent_id']} parent — please update to this memo's issue date. Other header fields (TO / PERFORMED BY / VERIFIED BY / CC) were also carried over; please confirm the verifier.", author=AUTHOR)
flags.append(("Memo header, DATE / VERIFIED BY", "Carried over from the parent — update the date and confirm the verifier."))

# ------------------------------------------------------------------ 2. executive summary
t1 = d.tables[1]
if CFG["pkg_strength"]:
    old = t1.rows[5].cells[2].text; set_cell(t1.rows[5].cells[2], CFG["pkg_strength"])
    log.append(("Executive Summary, Applicable Package/Strength", old, CFG["pkg_strength"], "stability CSV (only 60 mg and 120 mg strengths in the CM data)", "Parent text was stale."))
    flags.append(("Executive Summary, Applicable Package/Strength", "Parent listed 10mg, 60mg, and 120mg; the CM data contain 60 mg and 120 mg only — corrected."))
old = t1.rows[9].cells[2].text; set_cell(t1.rows[9].cells[2], "12 months"); log.append(("Executive Summary, Age of Stability Data", old, "12 months", "stability CSV (max timepoint 12 M)", ""))
old = t1.rows[10].cells[2].text; set_cell(t1.rows[10].cells[2], CFG["n_lots"]); log.append(("Executive Summary, # Stability Lots", old, CFG["n_lots"], "stability CSV (distinct batches)", "Parent value differed from the batch inventory in the data." if old.strip() != CFG["n_lots"] else ""))
if STUDY == "0184":
    lots_runs = [r for p in t1.rows[10].cells[2].paragraphs for r in p.runs if r.text.strip()]
    d.add_comment(lots_runs, text="The parent stated 6 stability lots; the analysis data set contains 9 distinct batches (3 per strength: CTZKT/CTZKV/CTZKW 10 mg, CTXMB/CTXMC/CTXMD 60 mg, CTXMF/CTXMG/CTXMH 120 mg). Please confirm.", author=AUTHOR)
    flags.append(("Executive Summary, # Stability Lots", "Parent said 6; data contain 9 distinct batches — set to 9, please confirm."))
sum_cell = t1.rows[12].cells[2]; sum_paras = [p for p in sum_cell.paragraphs if p.text.strip()]
old = sum_paras[1].text
new_sum = ("The analysis supports up to a 24-month shelf-life for the drug product in bottle and blister packaging, for all strengths and dosage-unit "
           "configurations evaluated, under both the 25\u00b0C/60%RH and 30\u00b0C/75%RH storage conditions, against specification limits of 90.0\u2013110.0% "
           f"(assay), NMT 1.5% (impurity-degradants) and NMT 6.0% (water content). The scope of this result is limited to the drug product from the {CFG['process']} manufacturing process.")
set_para_text(sum_paras[1], new_sum)
log.append(("Executive Summary, Summary (2nd paragraph)", old, new_sum, "Tables 5-8: all 24-month worst-case estimates within the specification limits at 25°C and 30°C", ""))

# ------------------------------------------------------------------ 3. background / data handling
pb = find_para("The ASO team requested"); old = pb.text
if STUDY == "0185":
    for t in pb._p.iter(qn('w:t')):
        if t.text and "10 mg, 60 mg, and 120 mg" in t.text: t.text = t.text.replace("10 mg, 60 mg, and 120 mg", "60 mg and 120 mg")
    if "60 mg and 120 mg" not in pb.text:
        set_para_text(pb, old.replace("10 mg, 60 mg, and 120 mg", "60 mg and 120 mg"))
    pb.add_run(" Packaging configurations assessed in this memo are the 95-cc HDPE bottle (10- and 60-count) and the PVC/Aclar clear blister.")
    log.append(("Background, 1st paragraph", old, pb.text, "stability CSV (strengths and containers)", "Parent listed 10 mg; CM data are 60/120 mg. AMSKY blister excluded — see flags."))
else:
    pb.add_run(" Packaging configurations assessed are the bottle (10- and 60-count) and the blister.")
    log.append(("Background, 1st paragraph", old, pb.text, "stability CSV", ""))

pdh = find_para("Table 1 summarizes the stability batches"); flatten_ref_fields(pdh); old = pdh.text
for t in pdh._p.iter(qn('w:t')):
    if t.text and "up to 9 months" in t.text: t.text = t.text.replace("up to 9 months", "up to 12 months")
if "12 months" not in pdh.text: set_para_text(pdh, old.replace("9 months", "12 months"))
if pdh.text != old: log.append(("Data Handling, 1st paragraph", old, pdh.text, "stability CSV (timepoints 0-12 M)", ""))

# ------------------------------------------------------------------ 4. Table 1 (batch inventory)
t3 = d.tables[2]
units = raw.copy()
if STUDY == "0185": units = units[units["Container"] != "AMSKY-BLISTER-(HDPE)"]
def n_units(cond, pkg, strength):
    sub = units[(units["Storage_Condition"] == cond) & (units[CFG["pkg_col"]] == pkg) & (units["Strength"] == strength)]
    return len(sub[["Batch", CFG["dose_col"]]].drop_duplicates())
rows_t1 = []
for cond, clab in CONDS:
    for pkg, plab, kind in CFG["pkgs"]:
        grp = [n_units(cond, pkg, s) for s in CFG["strengths"]]; tot_pkg = sum(grp)
        for s, n in zip(CFG["strengths"], grp): rows_t1.append([clab, plab, smg(s), "-", str(n), str(n), str(tot_pkg)])
grand = sum(int(r[4]) for r in rows_t1)
rows_t1.append(["Total", "Total", "Total", "-", str(grand), str(grand), str(grand)])
assert len(t3.rows) - 2 == len(rows_t1), (len(t3.rows), len(rows_t1))
for i, vals in enumerate(rows_t1):
    tr = t3._tbl.findall(qn('w:tr'))[2 + i]; tcs = tr.findall(qn('w:tc')); ci = 0
    for tc in tcs:
        gs = tc_pr(tc).find(qn('w:gridSpan')); span = int(gs.get(qn('w:val'))) if gs is not None else 1
        vm = tc_pr(tc).find(qn('w:vMerge'))
        if not (vm is not None and vm.get(qn('w:val')) != 'restart'): tc_set_text(tc, vals[ci])
        ci += span
log.append(("Table 1 (batch inventory)", "parent counts (9-month column populated)", f"12-month column populated; per-row units (bottle = batches x dosage units); grand total {grand}", "stability CSV", "9-month column set to '-' (all units have 12-month data)."))
if STUDY == "0185":
    # parent footnote on 'Package' ("...two forms: Alcar Blister and PVC Blister ... merged") contradicts the per-container analysis -> drop it
    n_fn = 0
    for tr in t3._tbl.findall(qn('w:tr'))[:2]:
        for fr in list(tr.iter(qn('w:footnoteReference'))):
            fid = fr.get(qn('w:id')); run = fr.getparent(); run.getparent().remove(run); n_fn += 1
            try:
                fpart = d.part.part_related_by(docx.opc.constants.RELATIONSHIP_TYPE.FOOTNOTES)
                for fn_el in fpart.element.findall(qn('w:footnote')):
                    if fn_el.get(qn('w:id')) == fid: fpart.element.remove(fn_el)
            except Exception as e: print("footnote part:", e)
    if n_fn: log.append(("Table 1 header footnote ('Blister packaging originally came in two forms ... merged')", "footnote present", "removed", "—", "Contradicts the per-container analysis (PVC/Aclar only; AMSKY excluded)."))
    cap1 = para_after_table(t3._tbl)
    note = insert_paragraph_after(cap1, "Note: data for the AMSKY (HDPE) blister presentation were excluded from this memo; only the 95-cc HDPE bottle (10- and 60-count) and the PVC/Aclar clear blister are trended. The AMSKY results are available in the Analysis output folder.")
    d.add_comment(list(note.runs), text=("AMSKY blister excluded following the requestor's comments on the parent memo (\"Trend on only bottles (10 and 60ct) and Aclar Blisters. Do not trend Amsky\"; "
        "\"Seperate by strength and blister. No AMSKY\"). The headless stability_app run analysed AMSKY as its own container group (all results pass; e.g. 30°C KF 24-month upper estimate 4.70%), "
        "and these results are in Analysis\\output. Please confirm the exclusion."), author=AUTHOR)
    flags.append(("Table 1 note / whole memo", "AMSKY blister excluded per requestor comments on the parent — confirm."))

# ------------------------------------------------------------------ 5. methodology
pm = find_para("The factors evaluated in the stability data"); flatten_ref_fields(pm); old = pm.text
new_m = ("The factors evaluated in the stability data summarized in Table 1 include storage condition, packaging, strength, and dosage unit. Storage condition and "
         "packaging were treated as non\u2011poolable factors, and strength and dosage unit as poolability factors. For each attribute and each storage\u2011condition/packaging "
         "combination, mixed\u2011effects models were used to test the strength\u2011by\u2011time and dosage\u2011unit\u2011by\u2011time interactions at a 0.05 significance level "
         "(Table 10, Appendix). Where an interaction was significant, the stability analysis was performed separately for each level of that factor; otherwise the levels were pooled "
         "and the batch\u2011by\u2011dosage\u2011unit (and strength) combinations were treated as the batch units of the analysis.")
set_para_text(pm, new_m); log.append(("Methodology, 1st paragraph", old, new_m, "Analysis configuration (non-poolable: storage condition, package; poolable: strength, dosage unit)", ""))
pm2 = find_para("Stability profile was assessed using analysis of covariance"); old = pm2.text
ok = False
for t in pm2._p.iter(qn('w:t')):
    if t.text and "fitted in JMP" in t.text: t.text = t.text.replace("fitted in JMP", "fitted in R (Global Statistics stability analysis application)"); ok = True
if not ok: set_para_text(pm2, old.replace("fitted in JMP", "fitted in R (Global Statistics stability analysis application)"))
log.append(("Methodology, 2nd paragraph", old, pm2.text, "Analysis performed with the R stability_app engine (headless), not JMP", ""))
pm3 = find_para("A significance level of 0.05 was applied"); flatten_ref_fields(pm3)
pm4 = find_para("When the SSSI model is selected"); flatten_ref_fields(pm4)
pm5 = find_para("Consistent with STA"); old = pm5.text
pm5.add_run(" The 24\u2011month estimates in Tables 5\u20138 are the model intercept plus 24 times the 95% confidence limits of the slope; specification limits of 90.0\u2013110.0% (assay), "
            "NMT 1.5% (impurity\u2011degradants) and NMT 6.0% (water content) were applied.")
log.append(("Methodology, shelf-life paragraph", old, pm5.text, "User-specified spec limits; app value_shelf_lower/upper", "Water-content limit 6.0% per request (parent used 4.0%)."))

pdiss = find_para("A simulation was conducted to assess the probability of passing dissolution"); flatten_ref_fields(pdiss); old = pdiss.text
pdiss.add_run(" The simulation was performed with the DPD Statistics simdisso function (USP <711> three\u2011stage acceptance criteria, 100,000 simulated batches, seed 123456), "
              "which adds a between\u2011batch random effect (std\u2009between) and within\u2011batch variability (std\u2009within) to the process mean, so that the total standard "
              "deviation is \u221a(std\u00b2between + std\u00b2within). The process mean and the two components were estimated within each storage condition (all timepoints, "
              "strengths and packages pooled) by fitting a one\u2011way random\u2011effects model with batch as the random effect (REML): the fixed intercept, the batch standard "
              "deviation, and the residual standard deviation, respectively.")
log.append(("Methodology, Dissolution paragraph", old, pdiss.text, "simdisso_fn -DPD Statistics.R (REML estimator matches the Domino app)", ""))

# ------------------------------------------------------------------ 6. results intro
pri = find_para("summarize the results of the stability analysis"); flatten_ref_fields(pri); old = pri.text
txt = re.sub(r"Table 5\s*-\s*Table 8", "Table 5 \u2013 Table 8", pri.text)
txt = re.sub(r"\s*Poolability assessment for Dosage is on Table 10\.", "", txt)
txt = txt.rstrip() + " The poolability assessments for strength and dosage unit that determined the factor\u2011level combinations analysed are provided in Table 10 (Appendix). Results for the 40\u00b0C/75%RH accelerated condition are not reported here (available in the Analysis folder)."
set_para_text(pri, txt); log.append(("Results, intro paragraph", old, txt, "—", "REF fields flattened to literal text."))

# ------------------------------------------------------------------ 7. results tables (5-8) and plot grids
tbls = d.tables
blister_tpl_tbl, bottle_tpl_tbl = copy.deepcopy(tbls[6]._tbl), copy.deepcopy(tbls[8]._tbl)
plot_tpl_tbl = copy.deepcopy(tbls[7]._tbl)
strip_bookmarks(blister_tpl_tbl); strip_bookmarks(bottle_tpl_tbl); strip_bookmarks(plot_tpl_tbl)
# replace each results / plot table with the canonical structure
for ti in (6, 10):
    new = copy.deepcopy(blister_tpl_tbl); tbls[ti]._tbl.getparent().replace(tbls[ti]._tbl, new)
for ti in (8, 12):
    new = copy.deepcopy(bottle_tpl_tbl); tbls[ti]._tbl.getparent().replace(tbls[ti]._tbl, new)
for ti in (7, 9, 11, 13):
    new = copy.deepcopy(plot_tpl_tbl); tbls[ti]._tbl.getparent().replace(tbls[ti]._tbl, new)
tbls = d.tables

def rebuild_results_table(tbl, cond, pkg, kind):
    trs = tbl._tbl.findall(qn('w:tr'))
    # template rows: blister -> R2 (14 cells); bottle -> a split KF row (15 cells: Attr, Strength, Dosage, ...)
    if kind == "blister": tpl = copy.deepcopy(trs[2])
    else:
        tpl = copy.deepcopy(next(tr for tr in trs[2:] if len(tr.findall(qn('w:tc'))) == 15))
    for b in list(tpl.iter(qn('w:b'))) + list(tpl.iter(qn('w:bCs'))): b.getparent().remove(b)      # parent bolded out-of-spec values
    for hl in list(tpl.iter(qn('w:highlight'))): hl.getparent().remove(hl)
    for tr in trs[2:]: tbl._tbl.remove(tr)
    out_rows = []
    for tag, alab, spec, dec, lsl, usl in ATTRS:
        grs = groups_for(tag, cond, pkg)
        if not grs or all(pd.isna(r["slope"]) for _, _, r in grs):
            # N/A rows per strength (parent style)
            grs = [(s, None, None) for s in CFG["strengths"]]
        first = True; prev_strength = object()
        for s, dz, r in grs:
            vals = ["N/A"] * 6 + ["-", "N/A", "-", "N/A"] if r is None else result_values(r, spec, dec)
            slab = smg(s) if s else ALL_STR
            dlab = sct(dz) if dz else ALL_DOSE
            tr = copy.deepcopy(tpl); tcs = tr.findall(qn('w:tc'))
            cells = [alab if first else "", slab] + ([dlab] if kind == "bottle" else []) + vals + [lsl if first else "", usl if first else ""]
            assert len(cells) == len(tcs), (len(cells), len(tcs))
            for tc, v in zip(tcs, cells): tc_set_text(tc, v)
            set_vmerge(tcs[0], 'restart' if first else 'cont')
            set_vmerge(tcs[-1], 'restart' if first else 'cont'); set_vmerge(tcs[-2], 'restart' if first else 'cont')
            if kind == "bottle":
                same = (slab == prev_strength) and not first
                set_vmerge(tcs[1], 'cont' if same else 'restart')
                if same: tc_set_text(tcs[1], "")
            else:
                set_vmerge(tcs[1], None)
            prev_strength = slab; first = False
            tbl._tbl.append(tr); out_rows.append(cells)
    return out_rows

def rebuild_plot_table(tbl, cond, pkg):
    trs = tbl._tbl.findall(qn('w:tr')); tpl = copy.deepcopy(trs[1])
    for tr in trs[1:]: tbl._tbl.remove(tr)
    widths = [tc_width(tc) for tc in tpl.findall(qn('w:tc'))]
    placed = []
    for tag, alab, spec, dec, lsl, usl in ATTRS:
        if tag == "impurity": continue
        grs = [(s, dz, r) for s, dz, r in groups_for(tag, cond, pkg) if not pd.isna(r["slope"])]
        if not grs: continue
        dose_levels = sorted({dz for _, dz, _ in grs}, key=lambda x: (x is not None, str(x)))
        for dz in dose_levels:
            sub = [(s, r) for s, d2, r in grs if d2 == dz]
            tr = copy.deepcopy(tpl); tcs = tr.findall(qn('w:tc'))
            label = alab + (f" \u2013 {sct(dz)}" if dz else "")
            tc_set_text(tcs[0], label); set_vmerge(tcs[0], None)
            pooled = any(s is None for s, _ in sub)
            if pooled:
                r = sub[0][1]; fn = os.path.join(OUT, f"plot_{tag}_" + re.sub(r"[^A-Za-z0-9]+", "_", r["analysis_group"]) + ".png")
                assert os.path.exists(fn), fn
                set_gridspan(tcs[1], len(CFG["strengths"]), sum(widths[1:]))
                for tc in tcs[2:]: tr.remove(tc)
                add_picture_to_tc(tcs[1], fn, sum(widths[1:]))
                placed.append((label, "pooled strengths", os.path.basename(fn)))
            else:
                bys = {s: r for s, r in sub}
                for k, s in enumerate(CFG["strengths"]):
                    tc = tcs[1 + k]
                    if s in bys:
                        fn = os.path.join(OUT, f"plot_{tag}_" + re.sub(r"[^A-Za-z0-9]+", "_", bys[s]["analysis_group"]) + ".png")
                        assert os.path.exists(fn), fn
                        add_picture_to_tc(tc, fn, widths[1 + k]); placed.append((label, s, os.path.basename(fn)))
                    else: tc_set_text(tc, "N/A")
            tbl._tbl.append(tr)
    return placed

def fix_headers(tbl, kind):
    """'MSE' -> 'RMSE'; bottle tables: split the 2-column 'Strength' header into 'Strength' | 'Dosage'."""
    trs = tbl._tbl.findall(qn('w:tr'))
    for tr in trs[:2]:
        for tc in tr.findall(qn('w:tc')):
            if "".join(t.text or "" for t in tc.iter(qn('w:t'))).strip() == "MSE": tc_set_text(tc, "RMSE")
    if kind != "bottle": return
    grid = [int(g.get(qn('w:w'))) for g in tbl._tbl.find(qn('w:tblGrid')).findall(qn('w:gridCol'))]
    for ri, tr in enumerate(trs[:2]):
        tcs = tr.findall(qn('w:tc')); tc = tcs[1]
        gs = tc_pr(tc).find(qn('w:gridSpan'))
        if gs is None or gs.get(qn('w:val')) != '2': continue
        tc2 = copy.deepcopy(tc); tc.addnext(tc2)
        set_gridspan(tc, 1, grid[1]); set_gridspan(tc2, 1, grid[2])
        if ri == 0: tc_set_text(tc, "Strength"); tc_set_text(tc2, "Dosage")
        else: tc_set_text(tc, ""); tc_set_text(tc2, "")

results_dump = {}
table_map = [(6, 7, CONDS[0], CFG["pkgs"][0]), (8, 9, CONDS[0], CFG["pkgs"][1]), (10, 11, CONDS[1], CFG["pkgs"][0]), (12, 13, CONDS[1], CFG["pkgs"][1])]
for ti, pi, (cond, clab), (pkg, plab, kind) in table_map:
    rows = rebuild_results_table(tbls[ti], cond, pkg, kind); results_dump[ti] = rows; fix_headers(tbls[ti], kind)
    placed = rebuild_plot_table(tbls[pi], cond, pkg)
    log.append((f"Results table (docx table index {ti}) – {clab} {plab}", "parent rows", f"{len(rows)} rows rebuilt from stab_summary (groups per poolability outcome)", "stability_app headless run", ""))
    log.append((f"Plot grid (docx table index {pi}) – {clab} {plab}", "parent pictures", f"{len(placed)} plots placed", "stability_app plots (spec limits drawn with numeric labels)", ""))

def para_replace(p, old, new):
    """replace text that may span several runs (keeps fields/other runs intact)"""
    runs = p.runs; joined = "".join(r.text for r in runs); pos = joined.find(old)
    if pos < 0: return False
    end = pos + len(old); cum = 0; s = e = None
    for i, r in enumerate(runs):
        L = len(r.text)
        if s is None and cum + L > pos: s, s_off = i, pos - cum
        if cum + L >= end: e, e_off = i, end - cum; break
        cum += L
    if s == e: runs[s].text = runs[s].text[:s_off] + new + runs[s].text[e_off:]
    else:
        runs[s].text = runs[s].text[:s_off] + new
        for i in range(s + 1, e): runs[i].text = ''
        runs[e].text = runs[e].text[e_off:]
    return True
# captions: clear parent highlight artefacts; for 0185 name the blister/bottle types
for p in d.paragraphs:
    if p.style.name == "Caption":
        for r in p.runs:
            if r.font.highlight_color is not None: r.font.highlight_color = None
        if STUDY == "0185" and "Shelf-life determination" in p.text:
            para_replace(p, "in blister packaging", "in PVC/Aclar blister packaging"); para_replace(p, "in bottle packaging", "in HDPE bottle packaging")
if STUDY == "0185": log.append(("Captions Table 5-8", "blister/bottle", "PVC/Aclar blister / HDPE bottle", "container names in the CM data", ""))
log.append(("Captions (Table 8 'bottle', Table 9 '80Q')", "yellow highlight in parent", "highlight removed", "—", "Parent review artefacts."))

# footnotes below results tables: parent text says "(slope, slope se and 95%slope CI = 0)" while the CI columns still show the fitted CI -> make wording consistent
for p in d.paragraphs:
    if p.text.startswith("**p-value is greater than 0.05"):
        old = p.text
        set_para_text(p, "**p-value is greater than 0.05, and so there is no significant trend; the slope was treated as zero for the shelf-life determination and the 24-month estimate equals the intercept. Otherwise, Estimate = intercept + (24 x 95% slope confidence limit). SSSI [x] = separate slopes and intercepts; the representative batch unit x (order statistic, Table 3) is shown.")
log.append(("Footnotes under Tables 5-8", "parent wording", "clarified (slope treated as zero; SSSI [x] explained)", "—", ""))
for p in d.paragraphs:
    if p.text.startswith("Figure for Table"): flatten_ref_fields(p)

# ------------------------------------------------------------------ 8. dissolution table + plots
pdr = find_para("summarizes the simulation assessment of passing"); flatten_ref_fields(pdr); old = pdr.text
pdr.add_run(" The 'Combined' row pools the 25\u00b0C/60%RH and 30\u00b0C/75%RH data. The figures below show the observed 30\u2011minute batch means over time, separated by packaging and strength.")
log.append(("Results, Dissolution paragraph", old, pdr.text, "dissolution_results.csv", "Combined = 25°C + 30°C data (40°C not in scope of the memo)."))
t_diss = tbls[14]
def fp(v): return "-" if (pd.isna(v) or round(float(v), 4) <= 0) else f"{v:.4f}"
drows = []
for lab in ["25\u00b0C / 60% RH", "30\u00b0C / 75% RH", "Combined"]:
    r = diss[diss["Condition"] == lab].iloc[0]
    drows.append([lab, "30", f"{r['Mean']:.2f}", f"{r['Std']:.2f}", fp(r["P1"]), fp(r["P2"]), fp(r["P3"]), f"{r['Overall']:.2f}"])
assert len(t_diss.rows) - 1 == len(drows)
for i, vals in enumerate(drows):
    for tc, v in zip(t_diss._tbl.findall(qn('w:tr'))[1 + i].findall(qn('w:tc')), vals): tc_set_text(tc, v)
log.append(("Table 9 (dissolution)", "parent values", "; ".join(" | ".join(r) for r in drows), f"simdisso() + REML estimator ({CFG['diss_set']})", ""))
t_dp = tbls[15]; tr = t_dp._tbl.findall(qn('w:tr'))[1]; tcs = tr.findall(qn('w:tc'))
add_picture_to_tc(tcs[0], os.path.join(OUT, "disso_plot_25C60RH.png"), tc_width(tcs[0]))
add_picture_to_tc(tcs[1], os.path.join(OUT, "disso_plot_30C75RH.png"), tc_width(tcs[1]))
log.append(("Dissolution figures (below Table 9)", "parent JMP plots", "disso_plot_25C60RH.png / disso_plot_30C75RH.png (faceted by packaging x strength)", "dissolution CSV", "Per requestor comment on the parent: separated by packaging and strength."))

# ------------------------------------------------------------------ 9. conclusions
pc1 = find_para("The stability analysis presented in this memo indicates"); old1 = pc1.text
c1 = ("The stability analysis presented in this memo indicates a strong likelihood that the drug product will meet a 24\u2011month shelf life in blister and bottle packaging, for all "
      "strengths and dosage\u2011unit configurations evaluated, under both the long\u2011term (25\u00b0C/60%RH) and intermediate (30\u00b0C/75%RH) storage conditions, against "
      "specification limits of 90.0\u2013110.0% for assay, NMT 1.5% for impurity\u2011degradants and NMT 6.0% for water content. This conclusion assumes that the available stability "
      "batches are representative of future production and that the stability profile remains consistent.")
set_para_text(pc1, c1); log.append(("Conclusions, 1st paragraph", old1, c1, "Tables 5-8", ""))
nxt = Paragraph(pc1._p.getnext(), d._body); old2 = nxt.text
c2 = "The dissolution of the drug product has a high likelihood of meeting the Q = 80% at 30 minutes acceptance criterion at stage I of the USP <711> testing under both storage conditions."
set_para_text(nxt, c2); log.append(("Conclusions, 2nd paragraph", old2, c2, "Table 9", "Parent's 'certain strengths' caveat no longer applies with the 6.0% water-content limit."))

# ------------------------------------------------------------------ 10. references
for p in d.paragraphs:
    if p.text.startswith("Data: Z:\\"):
        old = p.text; set_para_text(p, f"Data: Z:\\Projects by Product\\Admilparant_LPA-1\\2026\\{CFG['folder']}\\Data & Request"); log.append(("References, Data path", old, p.text, "study folder", ""))
    if p.text.startswith("Analysis: Z:\\"):
        old = p.text; set_para_text(p, f"Analysis: Z:\\Projects by Product\\Admilparant_LPA-1\\2026\\{CFG['folder']}\\Analysis"); log.append(("References, Analysis path", old, p.text, "study folder", ""))

# ------------------------------------------------------------------ 11. poolability appendix table (index 16)
tpool = tbls[16]
def pool_row(tag, cond, pkg, kind):
    df = pool[tag]; r = df[df["group"] == f"{cond} | {pkg}"]
    if tag == "impurity" or len(r) == 0: return ["N/A", "N/A", "-" if kind == "blister" else "N/A", "-" if kind == "blister" else "N/A"]
    r = r.iloc[0]; npt = r["not_poolable_terms"] if isinstance(r["not_poolable_terms"], str) else ""
    joint = " x " in npt
    def cellp(col):
        v = r[col]
        if pd.isna(v): return (f"{r['p(Time x all factors)']:.4f}\u2020" if joint and not pd.isna(r.get("p(Time x all factors)", float('nan'))) else "N/A")
        return fmtp(float(v))
    def verdict(fname):
        return "Non-poolable" if (fname in npt) else "Poolable"
    ps_ = cellp("p(Time x Strength)"); vs = verdict("Strength")
    if kind == "blister": return [ps_, vs, "-", "-"]
    pdz = cellp(CFG["pool_dose_col"]); vd = verdict(CFG["dose_col"])
    return [ps_, vs, pdz, vd]
prow = []
for cond, clab in CONDS:
    for pkg, plab, kind in CFG["pkgs"]:
        for tag, alab in (("assay", "Assay"), ("impurity", "Impurity-Degradants"), ("kf", "Karl-Fischer (WC)")):
            prow.append([clab, plab, alab] + pool_row(tag, cond, pkg, kind))
        prow.append([clab, plab, "30min Dissolution", "-", "-", "-", "-"])
assert len(tpool.rows) - 1 == len(prow), (len(tpool.rows), len(prow))
joint_used = False
for i, vals in enumerate(prow):
    tr = tpool._tbl.findall(qn('w:tr'))[1 + i]; ci = 0
    for tc in tr.findall(qn('w:tc')):
        gs = tc_pr(tc).find(qn('w:gridSpan')); span = int(gs.get(qn('w:val'))) if gs is not None else 1
        vm = tc_pr(tc).find(qn('w:vMerge'))
        if not (vm is not None and vm.get(qn('w:val')) != 'restart'): tc_set_text(tc, vals[ci])
        if "\u2020" in vals[ci]: joint_used = True
        ci += span
log.append(("Table 10 (poolability)", "parent values", "filled from pool_summary_*.csv (16 rows)", "stability_app run_poolability_analysis()", ""))
if joint_used:
    ref = next(p for p in d.paragraphs if p.text.startswith("**p-value is greater"))
    fn = copy.deepcopy(ref._p); tpool._tbl.addnext(fn); fnp = Paragraph(fn, d._body)
    set_para_text(fnp, "\u2020 The individual strength-by-time and dosage-unit-by-time terms were not estimable in the fitted model for this group (fixed-effects fallback); "
                       "the joint strength x dosage-unit x time interaction p-value is shown and, being significant, both factors were treated as non-poolable (analysis split by strength and dosage unit).")
    d.add_comment(list(fnp.runs), text=("The app's poolability step fell back to a fixed-effects model for the bottle groups (random effects singular) and reported the joint "
        "Strength x Dosage x Time interaction as non-poolable while the individual factor terms were inestimable (NA). Left to its default, the app's stability step would NOT have split "
        "these groups (it splits only on individual factor p-values), pooling 18 batch units into one SSSI model. I forced the split by strength and dosage unit to honour the poolability "
        "result; the un-split alternative is available on request. See pool_summary_*_split_used.csv."), author=AUTHOR)
    flags.append(("Table 10 footnote †", "Bottle Karl-Fischer groups: split by strength and dosage forced on the joint interaction — confirm."))

# ------------------------------------------------------------------ 12. Figure 1 (impurities, all data)
fig_path = os.path.join(OUT, "figure1_impurities_all.png")
drawing_paras = [p for p in d.paragraphs if p._p.find('.//' + qn('w:drawing')) is not None and p.style.name == "BMS Body Text"]
if drawing_paras:
    p = drawing_paras[-1]
    for r in p.runs: r._r.getparent().remove(r._r)
    p.add_run().add_picture(fig_path, width=Emu(int(6.3 * 914400)))
    pf = find_para("Most measurements for impurities were below"); flatten_ref_fields(pf)
    log.append(("Figure 1", "parent JMP plot", "figure1_impurities_all.png", "stability CSV (non-zero impurity values)", ""))
else:
    # 0185 parent has no Stability Plots appendix -> add one after Table 10 (and its footnote, if any)
    last = tpool._tbl
    while last.getnext() is not None and last.getnext().tag == qn('w:p') and Paragraph(last.getnext(), d._body).text.startswith("\u2020"): last = last.getnext()
    app_head = next(p for p in d.paragraphs if p.style.name == "Appendix")
    h = copy.deepcopy(app_head._p); last.addnext(h); hp = Paragraph(h, d._body); set_para_text(hp, "Stability Plots")
    body_tpl = next(p for p in d.paragraphs if p.style.name == "BMS Body Text")
    b = copy.deepcopy(body_tpl._p)
    for ch in list(b):
        if ch.tag != qn('w:pPr'): b.remove(ch)
    h.addnext(b); bp = Paragraph(b, d._body)
    pic = copy.deepcopy(b); b.addnext(pic); pp = Paragraph(pic, d._body); pp.add_run().add_picture(fig_path, width=Emu(int(6.3 * 914400)))
    bp.add_run("Most measurements for impurities were below the reporting limit; hence the stability model\u2019s parameters were inestimable. Figure 1 shows the plot of all reportable data.")
    cap_tpl = next(p for p in d.paragraphs if p.style.name == "Caption")
    c = copy.deepcopy(cap_tpl._p)
    for ch in list(c):
        if ch.tag != qn('w:pPr'): c.remove(ch)
    pic.addnext(c); cp = Paragraph(c, d._body); cp.add_run("Figure 1: Plot of Impurities in all conditions and packaging.")
    log.append(("Appendix 'Stability Plots' + Figure 1", "not in parent", "added (impurity data plot)", "stability CSV", "Mirrors the 26-0119-family memo layout."))

# flatten any remaining REF fields (e.g. 'Table 4' in text)
for p in d.paragraphs: flatten_ref_fields(p)

# ------------------------------------------------------------------ save
out_docx = os.path.join(BASE, f"memo_{STUDY}.docx"); d.save(out_docx); print("SAVED", out_docx)

# ------------------------------------------------------------------ change log
with open(os.path.join(BASE, f"change_log_{CFG['study_id']}.md"), "w", encoding="utf-8") as f:
    f.write(f"# Change log — {CFG['study_id']} draft1 (built from {CFG['parent_id']} draft3)\n\n")
    f.write("## Results tables (rows written)\n\n")
    for ti, rows in results_dump.items():
        f.write(f"### docx table {ti}\n\n")
        for r in rows: f.write("| " + " | ".join(r) + " |\n")
        f.write("\n")
    f.write("## Edits\n\n| Location | Before | After | Source | Note |\n|---|---|---|---|---|\n")
    for loc, old, new, src, note in log:
        f.write(f"| {loc} | {str(old)[:300].replace(chr(10), ' ')} | {str(new)[:400].replace(chr(10), ' ')} | {src} | {note} |\n")
    f.write("\n## Flags (highlighted / commented in the memo)\n\n")
    for loc, note in flags: f.write(f"- **{loc}** — {note}\n")
    f.write("\n## How the requestor's comments on the parent were addressed\n\n")
    parent_comments = {
      "0184": [("please re-trend data with 6.0% as specification limit", "Water-content USL set to 6.0% in Tables 5-8, plots, text and conclusions."),
               ("For All Figures, please replace USL and LSL with actual, numeric specification limits.", "All stability plots draw dotted spec lines labelled 'USL = 110.0', 'LSL = 90.0', 'USL = 6.0', 'USL = 1.5'."),
               ("For both 25C and 30C graphs for dissolution, please separate by packaging and strength", "Dissolution figures are faceted by packaging (rows) x strength (columns), one figure per condition.")],
      "0185": [("update with 12M data", "Analysis re-run on the 12-month standardized data set; Table 1 and text updated to 12 months."),
               ("specification should be 6.0%", "Water-content USL set to 6.0% in Tables 5-8, plots, text and conclusions."),
               ("Trend on only bottles (10 and 60ct) and Aclar Blisters. Do not trend Amsky", "AMSKY blister excluded from the memo (Table 1 note + comment). AMSKY groups were still analysed by the app and are in Analysis\\output."),
               ("Seperate by strength and blister. No AMSKY", "Dissolution figures faceted by packaging (HDPE bottle / PVC/Aclar blister) x strength; AMSKY excluded from the dissolution table and figures (the all-container variant is in dissolution_results.csv).")],
    }[STUDY]
    for c, how in parent_comments: f.write(f"- Parent comment: \"{c}\" — {how}\n")
    f.write("\n## Analysis notes\n\n")
    f.write("- Engine: stability_app R functions run headlessly (run_poolability_analysis -> run_stability_analysis, nested batch units, shelf life 24 M, alpha per Table 2).\n")
    f.write("- Impurity-Degradants: values of 0 treated as below the reporting limit (missing); no group had >= 3 batch units with >= 3 timepoints, so all rows are N/A (Figure 1 shows the reportable values).\n")
    f.write("- 40°C/75%RH was analysed (files in Analysis\\output) but, as in the parent, is not reported in the memo.\n")
    f.write("- Dissolution: simdisso() with mu/sigmaB/sigmaW from the REML fit y ~ 1 + (1|Batch) (run_simdisso() in the shared DPD Statistics file); 'Combined' = 25°C + 30°C data.\n")
print("LOG rows", len(log), "flags", len(flags))
