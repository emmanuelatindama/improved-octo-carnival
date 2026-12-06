# Memo families and where each number goes

Both families share: header table (DATE / TO / PERFORMED BY / VERIFIED BY / CC / SUBJECT with the
study id), Executive Summary table (product info, applicable storage condition, package/strength,
age of data, # stability lots, summary paragraph), Background, Data Handling (attribute list +
Table 1 batch inventory + nitrosamine sentence), Methodology (ANCOVA, Table 2 α by batches,
Table 3 order statistics, slope-CI formulas, dissolution criteria Table 4), Results, Conclusions,
References (Data / Analysis paths of the study folder), Appendix "Preliminary Screening"
(poolability table), optional Appendix "Stability Plots" (all-data impurity figure).

## A. Initial stability-specification memo (e.g. 26-0162/0163/0165/0166 → 26-0180…0183)
- Results tables per storage condition: Attribute | Strength | Model | Slope | SE | p | RMSE |
  CI lo/hi | Degradation | Proposed LSL | USL (`spec_memo_values`). Footnotes `**` (no trend),
  `***` (SSSI), `*N/A` (inestimable).
- Dissolution tables per Q/time combination (85Q@30, 80Q@20&30, 75Q@20) × condition incl. 40°C and Combined.
- Plot grid: rows = condition × attribute; raw-data appendix table may exist (8 columns, 8 pt).
- Table 1 counts batches (3 per row), Total column per row.

## B. Shelf-life determination memo (e.g. 26-0119/0120 → 26-0184/0185)
- Results: Table 5 blister 25°C, 6 bottle 25°C, 7 blister 30°C, 8 bottle 30°C. Blister tables 14
  columns; bottle tables 15 (Strength + Dosage sub-column; header "Strength" spans both in the
  parent — split it into "Strength" | "Dosage"). Rows per analysis group (`result_values`); impurity
  N/A rows per strength. Spec-limit cells vertically merged per attribute.
- "Figure for Table N" grid after each table: columns = strengths, rows = attribute (× dosage when
  split). Pooled-strength fits span all strength columns (gridSpan).
- Table 9 dissolution (80Q @ 30 min; 25°C, 30°C, Combined) + two figures (25°C, 30°C).
- Table 10 poolability: Condition | Package | Attribute | Strength×Time p | Strength poolability |
  Dosage×Time p | Dosage poolability; dissolution rows "-"; blister dosage cells "-".
- Table 1 counts batch *units*: blister = batches, bottle = batches × dosage units; "Total (Package)"
  merged per condition × package; grand-total row.
- Conclusions: three paragraphs (stability, dissolution, scope "only applies to … process").

## Narrative sentences that always need attention
- Executive summary: # lots (distinct batches in the data — flag if the parent differs), age of
  data, package/strength list, the conclusion sentence (which conditions / strengths pass).
- Background strengths/packages; "up to N months" in Data Handling; Methodology factor sentence
  (which factors are non-poolable / poolable and how poolability was decided); software ("fitted in
  R (stability analysis application)"); spec limits sentence; dissolution estimator sentence.
- Results intro ("Table 5 – Table 8 …"; mention the poolability appendix and that 40°C is not reported).
- Dissolution paragraph: definition of "Combined", what the figures show.
- Conclusions must follow from the tables: list which conditions/strengths meet the shelf life and
  under which spec limits; remove parent caveats that no longer hold (or add new ones).
- References: Data / Analysis paths of the new study folder.

## Flags (highlight + Word comment, and list them in the reply)
DATE and verifier carried over; # lots differing from parent; containers/strengths excluded on
the strength of a parent reviewer comment; forced poolability splits; any convention choice the
user did not specify (Combined definition, 40°C not reported, zeros as missing).

## Change log (markdown, next to the memo)
Sections: results rows written (per table), edits table (location | before | after | source |
note), flags, how the requestor's parent comments were addressed, analysis notes.
