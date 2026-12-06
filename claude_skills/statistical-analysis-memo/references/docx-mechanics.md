# Word/OOXML mechanics that have caused rework

Use python-docx (1.2+) plus the raw-XML helpers in `scripts/docx_tools.py`. Pandoc and the skill
sandbox scripts of other skills are usually unavailable; Word COM (`win32com`) is available for PDF.

| Symptom | Cause | Fix |
|---|---|---|
| Writing to one cell overwrites another; labels vanish ("Water Content" gone, N/A over a picture) | vertically merged cells (`w:vMerge`) are one cell in python-docx | `unmerge_rows()` before writing, or skip continuation cells (`fill_table_rows` does) |
| Table 1 "Total = 6 per row" looks wrong | the Total cell is merged across rows | read the restart cell only |
| Replacement text not applied, no error | target text split across runs ("26-" + "0119") | `para_replace()` or `set_para_text()` |
| "Error! Reference source not found" / blank after Fields.Update | REF fields to parent bookmarks | `flatten_ref_fields()` to literal text before editing; keep SEQ caption fields |
| Caption shows a stray ".8/.9" | duplicate/dangling SEQ field in the parent | replace with cached result text, strip the trailing digit |
| Font differs in rebuilt cells | new cells created without the template's rPr | copy a template row/cell (`snapshot`, `copy.deepcopy`) and set text with `tc_set_text` |
| Bold numbers in one column of a rebuilt table | template row had bold out-of-spec values | `strip_formatting(tpl)` on the copied template row |
| Yellow words in captions ("bottle", "80Q") | parent review highlights | `clear_caption_highlights()` |
| Footnote ¹ on a header that no longer applies | parent footnote reference | `remove_footnote_refs()` |
| Old reviewer comments in the new memo | comments part copied with the document | `remove_all_comments()` first, then add your own |
| `FileNotFoundError` on save | Windows MAX_PATH with long memo names on the Z: share | save as `memo_<id>.docx` in the scratchpad, rename on copy |
| `PermissionError` on save/rebuild | Word COM still holds the file from the PDF export | `taskkill /IM WINWORD.EXE /F` before building (docx_to_pdf.py does it) |
| COM "object has disconnected" after export | Word quits early | ignore; PDF is already written. Do not call ComputeStatistics |
| `sed -i` path substitution did nothing | long/quoted Windows paths in Git Bash | edit files with Python / the Edit tool |
| Rscript -e segfault | inline expression quoting | write the R to a file and run it |
| Pictures in a plot grid cut off / tiny | cell width ≈ 2.5 in; legends with >12 entries overflow 3.6-in plots | wider plot + 2-column legend for big groups; spanned cell (gridSpan) for pooled fits |
| Blank page before an appendix | parent already has a page break + yours | remove the extra `pageBreakBefore` |
| Equation cells render empty in the text dump | OMML equations (Table 4 criteria) | leave them alone |

Picture sizing: cell width in twips × 635 = EMU; use ~97 % of the cell width. 6.5 × 3.6 in @ 220 dpi
plots read well at 2.5 in; faceted dissolution figures 6.5 × 4.6 in fit a half-page cell (4 in).

Checking your work: dump the built memo with `extract_docx.py` and diff against the parent dump
(only intended lines should differ); export the PDF and look at every results page, the plot grids
and the appendix. When updating an existing draft, diff draft N and N+1 dumps and state exactly
which tables changed.
