# Dump a .docx (paragraphs with styles + every table) to a text file for reading/diffing.
# Usage: py extract_docx.py <in.docx> <out.txt>
import sys, docx
from docx.document import Document
from docx.oxml.table import CT_Tbl
from docx.oxml.text.paragraph import CT_P
from docx.table import Table
from docx.text.paragraph import Paragraph

def iter_block_items(parent):
    parent_elm = parent.element.body if isinstance(parent, Document) else parent._tc
    for child in parent_elm.iterchildren():
        if isinstance(child, CT_P): yield Paragraph(child, parent)
        elif isinstance(child, CT_Tbl): yield Table(child, parent)

def dump(path, out_path):
    d = docx.Document(path); lines = []; ti = 0
    for block in iter_block_items(d):
        if isinstance(block, Paragraph):
            style = block.style.name if block.style else ""
            if block.text.strip() or "Heading" in style: lines.append(f"[{style}] {block.text}")
        else:
            ti += 1; lines.append(f"\n=== TABLE {ti} (idx {ti-1}; rows={len(block.rows)}, cols={len(block.columns)}) ===")
            for r_i, row in enumerate(block.rows):
                lines.append(f"  R{r_i}: " + " || ".join(c.text.strip().replace("\n", " | ") for c in row.cells))
            lines.append("=== END TABLE ===\n")
    try:
        for c in d.comments: lines.append(f"\n[COMMENT by {c.author}] {c.text}")
    except Exception: pass
    open(out_path, "w", encoding="utf-8").write("\n".join(lines)); print("done", out_path)

dump(sys.argv[1], sys.argv[2])
