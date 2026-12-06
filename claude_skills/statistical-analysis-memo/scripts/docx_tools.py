# -*- coding: utf-8 -*-
"""python-docx / raw-OOXML helpers for rebuilding a statistics memo from a parent template.
Import from the memo build script:  sys.path.insert(0, <skill>/scripts); from docx_tools import *
All functions take python-docx objects (Document / Paragraph / Table) or raw lxml elements (w:tc, w:tr) as noted.
"""
import copy, re
import pandas as pd
from docx.shared import Emu, Pt
from docx.oxml.ns import qn
from docx.oxml import OxmlElement
from docx.text.paragraph import Paragraph
from docx.enum.text import WD_COLOR_INDEX
import docx.opc.constants as _const

# ----------------------------------------------------------------- text in paragraphs / cells
def set_para_text(p, text):
    """Replace a paragraph's text keeping the first run's formatting (drops other runs' text)."""
    runs = p.runs
    if not runs: p.add_run(text); return
    runs[0].text = text
    for r in runs[1:]: r.text = ''

def set_cell(cell, text):
    paras = cell.paragraphs; set_para_text(paras[0], text)
    for extra in paras[1:]: extra._p.getparent().remove(extra._p)

def para_replace(p, old, new):
    """Replace `old` even when it spans several runs (field runs and other runs are left intact). Returns True if found."""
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

def find_para(d, substr, style=None):
    for p in d.paragraphs:
        if substr in p.text and (style is None or p.style.name == style): return p
    raise ValueError("paragraph not found: " + substr)

def insert_paragraph_after(p, text, bold=False, size=None):
    """New paragraph after p with p's paragraph properties and first-run character formatting."""
    new_p = copy.deepcopy(p._p)
    for child in list(new_p):
        if child.tag != qn('w:pPr'): new_p.remove(child)
    p._p.addnext(new_p); np_ = Paragraph(new_p, p._parent); r = np_.add_run(text)
    src = [rr for rr in p.runs if rr.text.strip()]
    if src and src[0]._r.find(qn('w:rPr')) is not None: r._r.insert(0, copy.deepcopy(src[0]._r.find(qn('w:rPr'))))
    if bold: r.bold = True
    if size: r.font.size = Pt(size)
    return np_

def para_after_table(d, tbl_el):
    nxt = tbl_el.getnext()
    while nxt is not None and nxt.tag != qn('w:p'): nxt = nxt.getnext()
    return Paragraph(nxt, d._body) if nxt is not None else None

def highlight_and_comment(d, runs, text, author):
    """Yellow-highlight runs and attach a Word comment — the convention for 'please confirm' items."""
    for r in runs: r.font.highlight_color = WD_COLOR_INDEX.YELLOW
    d.add_comment(runs, text=text, author=author)

# ----------------------------------------------------------------- raw cell helpers (w:tc)
def tc_pr(tc):
    tcPr = tc.find(qn('w:tcPr'))
    if tcPr is None: tcPr = OxmlElement('w:tcPr'); tc.insert(0, tcPr)
    return tcPr

def tc_text(tc): return "".join(t.text or "" for t in tc.iter(qn('w:t')))

def tc_set_text(tc, text):
    """Set a raw cell's text keeping first paragraph/run formatting; removes pictures and extra paragraphs."""
    ps = tc.findall(qn('w:p'))
    for extra in ps[1:]: tc.remove(extra)
    p = ps[0]
    for dr in p.findall('.//' + qn('w:drawing')): dr.getparent().getparent().remove(dr.getparent())
    runs = p.findall(qn('w:r'))
    if not runs: r = OxmlElement('w:r'); p.append(r); runs = [r]
    for r in runs[1:]: p.remove(r)
    r = runs[0]
    for el in r.findall(qn('w:t')) + r.findall(qn('w:br')): r.remove(el)
    t = OxmlElement('w:t'); t.set(qn('xml:space'), 'preserve'); t.text = text; r.append(t)

def set_vmerge(tc, mode):
    """mode: 'restart' (first cell of a vertical merge), 'cont' (continuation), None (remove)."""
    tcPr = tc_pr(tc)
    for vm in tcPr.findall(qn('w:vMerge')): tcPr.remove(vm)
    if mode:
        vm = OxmlElement('w:vMerge')
        if mode == 'restart': vm.set(qn('w:val'), 'restart')
        anchor = tcPr.find(qn('w:gridSpan'))
        if anchor is None: anchor = tcPr.find(qn('w:tcW'))
        if anchor is not None: anchor.addnext(vm)
        else: tcPr.insert(0, vm)

def set_gridspan(tc, n, width_twips):
    tcPr = tc_pr(tc)
    for g in tcPr.findall(qn('w:gridSpan')): tcPr.remove(g)
    if n > 1:
        g = OxmlElement('w:gridSpan'); g.set(qn('w:val'), str(n))
        tw = tcPr.find(qn('w:tcW'))
        if tw is not None: tw.addnext(g)
        else: tcPr.insert(0, g)
    tw = tcPr.find(qn('w:tcW'))
    if tw is not None: tw.set(qn('w:w'), str(width_twips)); tw.set(qn('w:type'), 'dxa')

def tc_width(tc):
    tw = tc_pr(tc).find(qn('w:tcW')); return int(tw.get(qn('w:w'))) if tw is not None else 2000

def is_vmerge_cont(tc):
    vm = tc_pr(tc).find(qn('w:vMerge')); return vm is not None and vm.get(qn('w:val')) != 'restart'

def grid_span(tc):
    gs = tc_pr(tc).find(qn('w:gridSpan')); return int(gs.get(qn('w:val'))) if gs is not None else 1

def strip_formatting(el, bold=True, highlight=True):
    """Remove bold / highlight from every run under el (parents bold out-of-spec values and highlight review items)."""
    tags = (['w:b', 'w:bCs'] if bold else []) + (['w:highlight'] if highlight else [])
    for tag in tags:
        for x in list(el.iter(qn(tag))): x.getparent().remove(x)

def strip_bookmarks(el):
    for tag in ('w:bookmarkStart', 'w:bookmarkEnd'):
        for b in list(el.iter(qn(tag))): b.getparent().remove(b)

def add_picture_to_tc(d, tc, path, width_twips, fill=0.97):
    ps = tc.findall(qn('w:p'))
    for extra in ps[1:]: tc.remove(extra)
    p = ps[0]
    for r in p.findall(qn('w:r')): p.remove(r)
    Paragraph(p, d._body).add_run().add_picture(path, width=Emu(int(width_twips * 635 * fill)))   # 1 twip = 635 EMU

# ----------------------------------------------------------------- table-level helpers
def fill_table_rows(tbl, rows, first_data_row=1):
    """Write `rows` (list of lists, one value per GRID column) into an existing table in place.
    Skips vertical-merge continuation cells and advances by gridSpan, so merged parents fill correctly."""
    trs = tbl._tbl.findall(qn('w:tr'))
    assert len(trs) - first_data_row == len(rows), (len(trs), first_data_row, len(rows))
    for i, vals in enumerate(rows):
        ci = 0
        for tc in trs[first_data_row + i].findall(qn('w:tc')):
            if not is_vmerge_cont(tc): tc_set_text(tc, vals[ci])
            ci += grid_span(tc)

def replace_table_with(tbl, template_tbl_el):
    """Swap a table's XML for a deep copy of another table's XML (canonical structure); strips bookmarks in the copy."""
    new = copy.deepcopy(template_tbl_el); strip_bookmarks(new); tbl._tbl.getparent().replace(tbl._tbl, new); return new

def delete_data_rows(tbl, keep):
    trs = tbl._tbl.findall(qn('w:tr'))
    for tr in trs[keep:]: tbl._tbl.remove(tr)
    return trs

def unmerge_rows(table, start_row):
    for tr in list(table._tbl.iterchildren(qn('w:tr')))[start_row:]:
        for tc in tr.iterchildren(qn('w:tc')):
            tcPr = tc.find(qn('w:tcPr'))
            if tcPr is not None:
                for vm in tcPr.findall(qn('w:vMerge')): tcPr.remove(vm)

# ----------------------------------------------------------------- fields, comments, footnotes
def flatten_ref_fields(p):
    """Replace every complex REF field in p by its cached result text (SEQ caption numbers are left as fields)."""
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
                sep = next((k for k in range(i, j + 1) if fld_type(children[k]) == 'separate'), None)
                res = [el for el in children[sep + 1:j] if el.tag == qn('w:r')] if sep is not None else []
                text = "".join((t.text or "") for el in res for t in el.iter(qn('w:t')))
                rpr = next((copy.deepcopy(el.find(qn('w:rPr'))) for el in res if el.find(qn('w:rPr')) is not None), None)
                new_r = OxmlElement('w:r')
                if rpr is not None: new_r.append(rpr)
                t = OxmlElement('w:t'); t.set(qn('xml:space'), 'preserve'); t.text = text; new_r.append(t)
                children[i].addprevious(new_r)
                for el in children[i:j + 1]: p._p.remove(el)
                n += 1; children = list(p._p); i = 0; continue
            i = j + 1
        else: i += 1
    return n

def flatten_all_ref_fields(d):
    return sum(flatten_ref_fields(p) for p in d.paragraphs)

def remove_all_comments(d):
    """Remove the parent's review comments (anchors in the body + entries in the comments part)."""
    body = d.element.body; n = 0
    for tag in ('w:commentRangeStart', 'w:commentRangeEnd'):
        for el in list(body.iter(qn(tag))): el.getparent().remove(el); n += 1
    for cr in list(body.iter(qn('w:commentReference'))):
        r = cr.getparent(); r.getparent().remove(r)
    try:
        cpart = d.part.part_related_by(_const.RELATIONSHIP_TYPE.COMMENTS)
        for c in list(cpart.element): cpart.element.remove(c)
    except Exception: pass
    return n

def remove_footnote_refs(d, container_el):
    """Delete footnote references found under container_el (e.g. a table header) and their footnotes."""
    n = 0
    for fr in list(container_el.iter(qn('w:footnoteReference'))):
        fid = fr.get(qn('w:id')); run = fr.getparent(); run.getparent().remove(run); n += 1
        try:
            fpart = d.part.part_related_by(_const.RELATIONSHIP_TYPE.FOOTNOTES)
            for fn in fpart.element.findall(qn('w:footnote')):
                if fn.get(qn('w:id')) == fid: fpart.element.remove(fn)
        except Exception: pass
    return n

def clear_caption_highlights(d):
    for p in d.paragraphs:
        if p.style.name == "Caption":
            for r in p.runs:
                if r.font.highlight_color is not None: r.font.highlight_color = None

# ----------------------------------------------------------------- result formatting (stability_app stab_summary rows)
def fmt4(x): return f"{x:.4f}"
def fmtp(x): return "<.0001" if x < 0.0001 else f"{x:.4f}"

def pretty_unit(u):
    u = re.sub(r"(\d+)-Dosage-Unit|(\d+)-DU", lambda m: (m.group(1) or m.group(2)) + "ct", u)
    return u.replace("-mg", "mg")

def result_values(r, spec, dec):
    """Shelf-life memo row from a stab_summary record.
    -> [model, intercept, slope, se, p, rmse, ci_lo, ci_hi, est_lo, est_hi]; p>0.05 => '**' and estimate = intercept."""
    if pd.isna(r["slope"]) or not isinstance(r["model_code"], str) or not r["model_code"]:
        return ["N/A"] * 6 + ["-", "N/A", "-", "N/A"]
    model = r["model_code"]
    if model == "SSSI" and isinstance(r["worst_batch"], str) and r["worst_batch"]: model += f" [{pretty_unit(r['worst_batch'])}]"
    sig = r["slope_p"] <= 0.05
    p = fmtp(r["slope_p"]) + ("" if sig else "**"); ic = f"{r['intercept']:.{dec}f}"
    est_lo, est_hi = (f"{r['value_shelf_lower']:.{dec}f}", f"{r['value_shelf_upper']:.{dec}f}") if sig else (ic + "**", ic + "**")
    ci_lo, ci_hi = fmt4(r["slope_CI_lower"]), fmt4(r["slope_CI_upper"])
    if spec == "upper": ci_lo, est_lo = "-", "-"
    return [model, ic, fmt4(r["slope"]), fmt4(r["slope_SE"]), p, fmt4(r["rmse"]), ci_lo, ci_hi, est_lo, est_hi]

def spec_memo_values(r, spec):
    """Initial-specification memo row (proposed limits) from a stab_summary record.
    -> [model, slope, se, p, rmse, ci_lo, ci_hi, degradation, proposed_LSL, proposed_USL]; p>0.05 => degradation '0.00**',
    limits = T0 min/max -/+ z*RMSE."""
    if pd.isna(r["slope"]): return ["N/A"] * 5 + ["-", "N/A", "N/A", "-", "N/A"]
    z, rmse, sig = r["z_alpha"], r["rmse"], r["slope_p"] <= 0.05
    model = r["model_code"] + ("***" if r["model_code"] == "SSSI" else "")
    if sig: deg = f"{r['degradation']:.2f}"; lsl, usl = r["proposed_LSL"], r["proposed_USL"]
    else:   deg = "0.00**"; lsl = r["value_T0_min"] - z * rmse; usl = r["value_T0_max"] + z * rmse
    return [model, fmt4(r["slope"]), fmt4(r["slope_SE"]), fmtp(r["slope_p"]), fmt4(rmse), fmt4(r["slope_CI_lower"]), fmt4(r["slope_CI_upper"]), deg,
            ("-" if spec == "upper" else f"{lsl:.1f}"), f"{usl:.1f}"]

def parse_group(g, strengths, dose_levels):
    """'cond | pkg | 60-mg | 10-DU' -> (cond, pkg, strength or None, dose or None)."""
    parts = [s.strip() for s in g.split("|")]
    strength = next((p for p in parts[2:] if p in strengths), None)
    dose = next((p for p in parts[2:] if p in dose_levels), None)
    return parts[0], parts[1], strength, dose

def fmt_prob(v): return "-" if (pd.isna(v) or round(float(v), 4) <= 0) else f"{v:.4f}"

def write_change_log(path, title, results_dump, log, flags, parent_comments=None, notes=None):
    with open(path, "w", encoding="utf-8") as f:
        f.write(f"# Change log — {title}\n\n## Results tables (rows written)\n\n")
        for k, rows in (results_dump or {}).items():
            f.write(f"### {k}\n\n")
            for r in rows: f.write("| " + " | ".join(map(str, r)) + " |\n")
            f.write("\n")
        f.write("## Edits\n\n| Location | Before | After | Source | Note |\n|---|---|---|---|---|\n")
        for loc, old, new, src, note in log:
            f.write(f"| {loc} | {str(old)[:300].replace(chr(10), ' ')} | {str(new)[:400].replace(chr(10), ' ')} | {src} | {note} |\n")
        f.write("\n## Flags (highlighted / commented in the memo)\n\n")
        for loc, note in flags: f.write(f"- **{loc}** — {note}\n")
        if parent_comments:
            f.write("\n## How the requestor's comments on the parent were addressed\n\n")
            for c, how in parent_comments: f.write(f"- Parent comment: \"{c}\" — {how}\n")
        if notes:
            f.write("\n## Analysis notes\n\n")
            for n in notes: f.write(f"- {n}\n")
