---
name: statistical-analysis-memo
description: End-to-end statistics memo production for GPS Statistics requests. It runs one or two analyses headlessly from the user-supplied codebases (any R or Python app; stability/shelf-life poolability+ANCOVA and dissolution simdisso USP 711 have ready-made drivers, other codebases get a driver written on the spot), then build a new Word memo from an older "parent" memo template, filling every results table, plot grid and narrative sentence from the fresh results, with a change log. Use whenever the user supplies data plus an app/codebase folder plus a parent .docx and asks to "perform the analysis", "create the memo", "repeat the same analysis for study 26-XXXX", "redo/update the memo with new data", "re-trend with new spec limits", or to check that a draft still matches re-run results, even if only one analysis is mentioned or they say "same as before". Invoke with no inputs to get the input template. Not for narrative-only proofreading of a memo against its own tables (docx-narrative-table-sync) or one-off plots.
---

# Statistical analysis (1 or 2 codebases) → statistics memo

You are reproducing, for a new study, what a GPS Statistics statistician does by hand: run analysis 1
with codebase app1, run analysis 2 with codebase app2 (if given), and write the memo in the house
template. The codebases are whatever the user points at. Two are known and have ready-made drivers
(stability/shelf-life app, dissolution simdisso); for any other codebase follow "Unknown codebase"
below.
The parent memo is the template for structure, wording and formatting; the **numbers must all
come from the analysis you run now**, never from the parent.

## Invoked with no inputs, or with "inputs" / "help" / "template"

Do not start any analysis. Reply with the request template below (verbatim, as a code block), ask
the user to fill it in and paste it back, and wait. Lines marked *optional* may be deleted.
When the user pastes it back, parse it, echo a one-line summary of what you understood, confirm
the settings listed under "Settings you should confirm", then start the workflow.

```
data1 (stability CSV):            
data1 handling notes:             batch column = ; non-poolable factors = ; poolable factors = ; report conditions = ; strengths/packages to include or exclude = 
app1 (stability app folder):      
attributes1 (name[LSL, USL]):     e.g. Assay[90.0, 110.0], Impurity[N/A, 1.5], Karl-Fischer[N/A, 6.0]
data2 (dissolution CSV, optional):
data2 handling notes (optional):  Q and time point(s) = ; conditions to report = ; exclusions = 
app2 (simdisso file / folder):    
attributes2 (optional):           e.g. Dissolution 30min Q80
parent (template memo .docx):     
student:                          "not available" (create draft1 in <Report folder>)  OR  path to the current draft
shelf life (months, default 24): 
```

If some lines are left blank, ask only for those; infer the rest from the data and the parent
as described in the Inputs table.

## Inputs (collect all of these before starting)

| Input | What it is | If missing |
|---|---|---|
| `data1` | data for analysis 1 (CSV/XLSX; e.g. stability: one row per batch × timepoint × factor levels × replicate) | ask |
| `data1 handling notes` | which strengths / packages / conditions to analyse or report; which factors are poolable vs non-poolable; which column is batch | ask only if not inferable from data + parent |
| `app1` | codebase for analysis 1 (R or Python app/folder/file). Run headlessly, never through its UI | ask |
| `attributes1` | attributes + spec limits, e.g. `Assay[90, 110], Impurity[N/A, 1.5], KF[N/A, 6.0]`. `N/A` lower limit ⇒ one-sided upper spec | if "not available", let the app propose limits |
| `data2` | data for analysis 2 (e.g. dissolution: one row per vessel, columns per time point like `30min`) | optional |
| `data2 handling notes` | conditions to report, Q and time point(s), any container/strength exclusions | infer from parent if absent |
| `app2` | codebase for analysis 2 (e.g. the `simdisso` R file) | ask if data2 given |
| `attributes2` | e.g. `Dissolution 30min Q80`; several Q/time combinations ⇒ several tables | infer from parent |
| `parent` | older memo .docx used as template | required |
| `student` | "not available" ⇒ create draft1 from the parent; a path ⇒ update that draft (draft N+1) | — |

Settings you should confirm with the user when they are not stated (ask once, up front, in one
message): spec limits & sidedness, shelf-life horizon (default 24 M), which storage conditions
are reported, batch definition ("batch only, not batch×pf1×pf2"), dose context
(highest strength = commercial dose, lower = titration dose, titration is always blister).

## Workflow

Work in the scratchpad; copy deliverables to the study's `Report` and `Analysis\output` folders
at the end. Keep a running `log` (location, before, after, source, note) and `flags`
(items needing the user's confirmation) — they become the change log.

### 1. Inspect the inputs (do not skip)

1. `Rscript scripts/inspect_data.R <stability.csv> <dissolution.csv>` — factor levels, batch ×
   condition × timepoint inventory, attribute ranges and **zero counts** (zeros in impurity
   columns mean "below reporting limit" and are treated as missing).
2. `py scripts/extract_docx.py <parent.docx> parent.txt` — read the whole dump. Identify every
   table (index, purpose), captions, SEQ/REF fields, plot grids, footnotes, and **reviewer
   comments**. Parent comments from the requestor (e.g. "use 6.0% as spec", "do not trend
   AMSKY", "separate dissolution graphs by package and strength") are change requests for the
   new memo: quote them to the user, apply the ones that match the user's instructions, and
   record how each was handled in the change log. Do not silently act on one that changes scope
   (e.g. excluding a container) — apply it, flag it with a Word comment, and say so in your reply.
3. Compare parent ↔ data: strengths, packages, batch counts, max timepoint, spec limits. Every
   mismatch is either a parent artefact to correct (and log) or a question for the user.

See `references/memo-structure.md` for the two memo families seen so far (initial
specification-limit memo; shelf-life determination memo) and what each table contains.

### Unknown codebase (app1 or app2 is not the stability app / simdisso file)

1. Read the codebase: entry points (`app.R`, `server.R`, `R/*.R`, `main.py`, `src/`), the function
   that produces the numbers shown in its UI, and its arguments. Prefer calling that function
   directly over re-implementing it — the memo must equal what the app would show.
2. Write a small driver (R or Python, in the scratchpad, later copied to `Analysis\output`) that
   loads the data, applies the handling notes, calls the function per attribute/group, and writes
   tidy CSVs (one row per reported group, columns named as the memo's table headers) plus one plot
   per group. Model it on `scripts/run_stability.R` / `scripts/run_dissolution.R`.
3. Verify the driver on one case the user can check (a number already in the parent memo, or the
   app's own UI) before producing everything. Say in the reply that this driver is new and what it
   was checked against.
4. Map the CSV columns onto the parent's tables in step 4; `result_values()` /
   `spec_memo_values()` are the two formatters seen so far — add one if the table layout differs.

### 2. Analysis 1 — stability app (ready-made driver)

Write a JSON config (see `assets/config_example.json`) and run
`Rscript scripts/run_stability.R config.json`. The script sources `app1/R/*.R` and calls the
app's own `run_poolability_analysis()` then `run_stability_analysis()` for each attribute, so the
numbers equal what the app would show. It writes `pool_summary_*.csv`, `stab_summary_*.csv`,
`sssi_*.csv`, one plot per analysis group (spec limits drawn with numeric labels) and a
`figure_<attr>_all_data.png` for attributes that could not be modelled.

Conventions baked into the script (explained in `references/analysis-conventions.md`):
- non-poolable factors define the analysis groups; poolable factors are pooled unless their
  factor-by-time interaction is significant (α 0.05), in which case the group is split;
- **split override**: when the app flags only the *joint* interaction (individual p-values NA),
  force the split by every factor in the term — otherwise the app silently pools;
- batch-count α (3→0.25, 5→0.20, 10→0.13, 20→0.066), CSCI/CSSI/SSSI with order-statistic
  worst batch, nested batch units (batch × pooled factors);
- zeros in listed columns → NA; groups with <3 batch units with ≥3 timepoints → N/A rows.

Read the printed summaries. Sanity-check: models per group, slopes' signs, 24-month estimates
versus spec limits, anything "Not analysed". Decide the memo conclusion from these numbers.

### 3. Analysis 2 — dissolution simdisso (ready-made driver)

`Rscript scripts/run_dissolution.R config.json`. For each reported condition (and the
"Combined" pool) it estimates `mu`, `sigmaB`, `sigmaW` by REML from `y ~ 1 + (1|Batch)` —
the estimator that reproduces the Domino dissolution app to 4 decimals — then calls the
codebase's `simdisso(Q, mu, sigmaB, sigmaW, 100000, 6, 6, 12, seed = 123456)`. Output:
`dissolution_results.csv` (Mean, Std = √(σB²+σW²), stage probabilities, Overall) and
per-condition trend figures faceted by package × strength. Define "Combined" as the pool of the
conditions actually reported in the memo and say so in the memo text.

### 4. Build the memo (python-docx)

Copy the parent, then edit it with the helpers in `scripts/docx_tools.py` (import it). Order:

1. strip the parent's comments (`remove_all_comments`) — they belong to the old review;
2. header: swap the study id in SUBJECT; highlight DATE and add a comment ("carried over, update");
   carry over TO / PERFORMED BY / VERIFIED BY unless told otherwise;
3. executive summary table: package/strength, age of data, # lots (count distinct batches from
   data; flag if it differs from the parent), summary conclusion sentence;
4. background / data handling / methodology paragraphs: rewrite the sentences that describe
   factors, poolability approach, software ("fitted in R (stability analysis application)" not
   JMP), spec limits, dissolution estimator. Flatten REF fields first (`flatten_ref_fields`) so
   edits do not land inside field code;
5. batch inventory table: fill in place with vMerge-aware writes (`fill_table_rows`);
6. results tables: replace each table's XML with a canonical copy (blister-style 14 columns,
   bottle-style 15 columns with a Dosage sub-column), then rebuild data rows from
   `stab_summary_*.csv` with `result_values()` formatting (intercept/estimates 1 dp for assay,
   2 dp otherwise; slopes/SE/RMSE/CI 4 dp; `<.0001`; `**` when p > 0.05 and estimate = intercept;
   `SSSI [batch]`; `-` for the unused side of one-sided specs). Strip bold/highlight from the
   template row — parents bold out-of-spec values;
7. plot grids: one row per attribute (× dosage level when split); per-strength pictures, or one
   picture spanning all strength columns (`set_gridspan`) when strengths were pooled;
8. dissolution table + figures; poolability appendix table (+ † footnote for forced splits);
   impurity all-data figure; conclusions; references (Data/Analysis paths of the new study);
9. save with a short name (Windows MAX_PATH), export a PDF preview (`py scripts/docx_to_pdf.py`),
   then rename on copy to the Report folder.

Then dump the new memo with `extract_docx.py`, read it end to end, and look at the PDF pages
(tables, plot grids, legends). Fix anything that reads wrong — a long legend cut off, a header
still saying "MSE", a caption still naming the old package — and rebuild. Only then deliver.

### 5. Deliver

- `Report\<memo name>_draftN.docx`, `..._preview.pdf`, `..._change_log.md`;
- `Analysis\output\stability_app_headless\` (CSV summaries, run log, scripts),
  `Analysis\output\dissolution_simdisso\`, `Analysis\output\plots\`.
- Reply with: the conclusion in one sentence, a small table of the key numbers, and the list of
  decisions the user must confirm (each also flagged in the memo with a highlight + comment).

### 6. Re-check requests ("does the draft still match new data?")

Re-run steps 2–3 into a separate folder, then compare `stab_summary_*`, `pool_summary_*` and
`dissolution_results.csv` column by column (max absolute difference). Report "identical" or list
the rows that changed; rebuild the memo only if numbers changed, as the next draft number, and
diff the two dumps so the user can see that only the intended tables changed.

## Bundled files

- `scripts/inspect_data.R`, `scripts/run_stability.R`, `scripts/run_dissolution.R` — analysis drivers (JSON config, `assets/config_example.json`).
- `scripts/docx_tools.py` — docx helpers + result formatters; `scripts/extract_docx.py`; `scripts/docx_to_pdf.py`.
- `assets/example_build_shelf_memo.py` — a complete, working memo builder for the shelf-life family
  (26-0184/26-0185 from 26-0119/26-0120). Start from it when the parent has the same structure;
  adapt the table indices and CFG block otherwise. `assets/example_run_shelf.R` is its paired driver.
- `references/analysis-conventions.md`, `references/memo-structure.md`, `references/docx-mechanics.md`.

Requirements: R ≥ 4.x with lme4, lmerTest, ggplot2, jsonlite; Python with python-docx ≥ 1.2,
pandas, pywin32 (PDF export via Word on Windows).

## Things that bite (read `references/docx-mechanics.md` before editing a parent)

- vertically merged cells share one python-docx cell: un-merge or skip continuation cells;
- text to replace is often split across runs — use the run-spanning `para_replace`;
- REF fields render fine until Word updates them; flatten to literal text;
- Word COM keeps the .docx locked after a PDF export — `taskkill WINWORD` before rebuilding;
- `sed -i` on long Windows paths fails silently — edit with Python;
- parent artefacts to clear: highlights in captions, footnotes that no longer apply, bolded
  out-of-spec cells, "9 months" headers when data run to 12.
