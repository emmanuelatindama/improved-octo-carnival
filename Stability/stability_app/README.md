# Stability App — User Guide

An interactive Shiny application for ICH Q1A/Q1E-style stability and shelf-life
analysis. It mirrors JMP's degradation-analysis workflow: it tests whether study
factors can be **pooled**, selects the appropriate **degradation model** per
analysis group, picks the **worst-case batch**, and projects **proposed
specification limits**.

---

## What's New (October 2026)

- **JMP-style trend plots.** Each batch unit now draws as a **hollow marker**
  (distinct shape) in a saturated **red / green / blue** palette, observed points
  joined by thin **solid** connectors, on a bordered white `theme_bw` panel with
  a merged right-hand **Legend**. Pooled (common-slope/intercept) groups show a
  single dark-grey fit line with one grey band; split groups keep per-batch
  coloured lines and bands. Colours and shapes recycle past ten batches (§3.7).
- **Optional limit-line labels.** A new **"Label limit lines with their values"**
  toggle (on by default) controls the `USL = …` / `LSL = …` / `LIRL = …` text on
  the plots. Unchecking it keeps the dotted limit lines but drops the labels, for
  users who find them cluttered. The lines and the analysis are unchanged (§3.7).
- **"Batch only" is the default batch-unit mode.** The batch-unit selector now
  lists **Batch only** first and selects it by default; `Nested` (JMP
  `Batch[factors]`) remains one click away. Note this changes the out-of-the-box
  trend unit — switch to `Nested` for JMP-aligned nesting (§3.3).
- **IRL now uses `z_alpha` (normal quantile), not `t_df`.** The IRL formulae
  previously used `qt(0.975, df)` ≈ 2.0, while the proposed spec limits already
  used `qnorm(0.975)` = 1.96. Both now use the same `z_alpha` multiplier
  (1.96 two-sided, 1.645 one-sided), making IRL consistent with proposed limits
  (§3.6).
- **Slope-significance treatment (ICH Q1E).** When the slope p-value > 0.05 the
  slope and slope SE are treated as zero before computing `proposed_LSL`,
  `proposed_USL`, `LIRL` and `UIRL`. Companion columns `proposed_LSL_signif`,
  `proposed_USL_signif`, `LIRL_signif` and `UIRL_signif` always assume
  significance, so the researcher can compare both projections (§3.5).
- **Numeric-aware factor sorting.** Factor levels in "number + unit" format
  (e.g. "2.5 mg", "5 mg", "10 mg") are now sorted by the leading numeric value
  instead of plain-text order. Applied to analysis-group rows, the batch
  inventory table, and the memo's batch table.
- **Methodology text corrected.** The Word memo's methodology paragraph no
  longer says "significance level of 0.25 for batch-related terms and 0.05 for
  all other terms"; it now references significance levels based on the ICH
  guideline extension (Dong et al., 2018) for the number of batches analysed.

## What's New (September 2026)

- **Multiple response variables per run.** The response picker accepts several
  attributes; every analysis runs once per response and the results are
  reported **sequentially, in selection order** — Poolability and Stability
  each show one "Response *i* of *n*: &lt;attribute&gt;" block per response with
  that response's own tables, SSSI detail, plots and downloads (§3.8).
- **Per-response specification limits.** Each selected response has its own
  spec side + LSL/USL block, since attributes rarely share limits. A
  wrong-side limit blocks only its own response; the others still run.
- **One memo covering every attribute.** The Word memo keeps a single header,
  executive summary, background, methodology, references and appendix, and
  repeats the **Results** block per attribute (`Results — <Attribute>`), with
  tables numbered sequentially (Table 1 = batches, then poolability/stability
  per attribute) and per-attribute figures. Attributes can be unticked from
  the memo without re-running the analysis (§3.9).
- **Cross-response downloads.** With two or more responses: one CSV of every
  stability table with `Attribute` as the first column, one ZIP of all SSSI
  tables, and one ZIP of all plots (both response-prefixed).
- **Poolability table downloads.** The decision summary and the full ANOVA
  table each export as CSV per response, plus all-response bundles (§4.1).
- **"Lot" columns recognised.** The batch column is detected from a name
  containing "batch" **or** "lot" (word-anchored, so `Pilot`/`Plot`/`Ballot`
  are ignored). With several candidates the first is used, listed in *Detected
  columns*, and flagged by a warning in Data Preview (§2).
- **Tighter plot y-axis.** The shared y-range now comes from the datapoints,
  the fitted lines and the spec limits rather than the confidence-band edges,
  so one fanned-out band no longer leaves every other plot mostly empty.
  Bands are clipped at the panel edge instead (§3.7).
- **Batch inventory in Data Preview.** A summary table per response counting
  batches by factor-level combination and total storage duration, laid out like
  Table 1 of the house shelf-life reports (§3.1).
- **Batches need 3 DISTINCT timepoints.** The drop rule counts distinct
  timepoints, not rows, so replicate measurements at the same timepoint no
  longer keep a batch in the analysis. Previously a batch measured twice at
  each of two timepoints (4 rows, 2 timepoints) survived, and its zero
  residual variance produced a near-zero slope SE — which could make slopes
  look non-poolable and hand that batch the worst-batch role (§3.1a).
- **Minimum 3 batches per factor-level combination.** Poolability and stability
  are performed only for combinations holding at least 3 batch units, counted
  after the timepoint rule above. Applied by both engines — including
  sub-groups created by a poolability split — and dropped combinations are
  reported in Data Preview and as noted rows in the tables rather than
  vanishing (§3.1a).
- **Crossing time reported without a horizon threshold.** `crossing_time` now
  shows the earliest crossing however far beyond the shelf life it falls,
  instead of going blank past 3 shelf lives (§3.6).
- **New "Stability Analysis Problems" tab.** Diagnostics only, in its own file
  `R/problems.R`. Flags groups whose crossing time is governed by a batch with
  too little residual df to support it (a 3-timepoint batch, df = 1, whose band
  can already touch a limit at T0), and shows those groups' table and plots with
  every batch still plotted but the thin batches' unreliable confidence bands
  withheld. Says *"No issues encountered in this run."* when
  clean. The main results are untouched (§4.4).
- **Batch traces on the plots.** Besides the fitted trend line, a thin solid
  line of the same colour joins each batch unit's observed points in time
  order, so a single batch can be followed by eye. Replicates at one timepoint
  are averaged for that line only; every point is still plotted (§3.7).
- **Labelled reference limits on the plots.** LSL/USL and LIRL/UIRL now run the
  same span — from T0 to the right edge — and each is labelled with its value
  to one decimal place. Spec labels sit outside their line (USL above, LSL
  below) and release-limit labels inside it (UIRL below, LIRL above), so the
  two never overlap even when the values nearly coincide (§3.7).

## What's New (July 2026)

- **Spec-side / limit concordance check** — before Phase 3 runs, the app
  validates the provided LSL/USL against the selected spec side. A wrong-side
  limit (e.g. "Upper only" with an LSL) or an inverted spec (`USL ≤ LSL`)
  **blocks** the run with a clear message; a missing matching limit only
  **warns** (analysis proceeds, spec-dependent outputs left blank).
- **Expected crossing time (ICH Q1E shelf life)** — new `crossing_time` column:
  the earliest time the selected model's confidence band reaches the relevant
  spec limit. For not-poolable (SSSI) groups this uses each batch's **own
  individual regression** and reports the earliest across batches, matching JMP.
- **Internal Release Limits** — new `LIRL` / `UIRL` columns: the release value
  that keeps the shelf-life projection within spec (see §3.6).
- **Projected value at shelf life** — new `value_shelf` / `value_shelf_lower` /
  `value_shelf_upper` columns: `intercept + shelf_life × slope` (and × the
  lower/upper 95% CI slope).
- **Model codes & residual DF** — new `model_code` (**CSCI / CSSI / SSSI**) and
  `df` columns; the long `selected_model` text is hidden from the table (kept in
  the data for the report). An `intercept` column is shown just before `slope`.
- **Per-batch detail for SSSI** — a secondary table lists every batch as though
  it were the selected one (pooled SE/CI/RMSE/df, plus degradation, proposed
  limits and IRL), with its own `n` and individual `crossing_time`.
- **IRL plot markers** — an optional toggle overlays each group's LIRL/UIRL as
  short green dotted segments near T0 on the trend plots.
- **Table downloads** — the stability summary exports as a full-precision CSV,
  and each separate-slope (SSSI) per-batch table downloads separately (with a
  ZIP of all of them when there is more than one SSSI group).
- **Consistent display rounding** — 4 dp (slope/SE/p/RMSE/CI), 2 dp (intercept,
  limits, IRL, projected values, degradation), 1 dp (time); full precision is
  retained in the data and downloads.

## What's New (June 2026)

- **Generate Report tab** — produce a BMS-style Word memo (`.docx`) from the
  analysis, with a **live preview** that mirrors the download. The Memorandum,
  product, requestor, and narrative fields are editable and seeded from
  ICH Q1A/Q1E-aligned templates. Includes an **optional data-lock form upload**
  (PDF/DOCX/XLSX) that auto-fills product/requestor fields (visible placeholders
  are kept when a form or field is absent), embedded **trend plots**, and a
  **landscape raw-data appendix**. Styling matches the house stability-memo
  format (Times New Roman body, Arial headings, "Page X of Y" footer).
- **Adjustable layout** — **drag the divider** to resize the inputs vs. results
  panels, and use the **Hide / show inputs** button to collapse the sidebar for
  more viewing room. The Generate Report tab's inputs/preview divider is also
  draggable (double-click any divider to reset to the default split).
- **New dependencies** (auto-installed via `renv`): `officer`, `flextable`,
  `pdftools` for the report engine, isolated in `R/report.R`.

---

## Table of Contents

1. [Quick Start](#1-quick-start)
2. [User Inputs](#2-user-inputs)
3. [What the App Does](#3-what-the-app-does)
   - [3.1 Data Reading & Preprocessing](#31-data-reading--preprocessing)
   - [3.1a Analysis Eligibility](#31a-analysis-eligibility-applies-to-both-phases)
   - [3.2 Poolability Assessment (Phase 2)](#32-poolability-assessment-phase-2)
   - [3.3 Stability Analysis (Phase 3)](#33-stability-analysis-phase-3)
   - [3.4 Worst-Batch Selection](#34-worst-batch-selection)
   - [3.5 Proposed Spec Limits & Degradation](#35-proposed-spec-limits--degradation)
   - [3.6 Crossing Time & Internal Release Limits](#36-crossing-time--internal-release-limits)
   - [3.7 Trend Plots](#37-trend-plots)
   - [3.8 Multiple Response Variables](#38-multiple-response-variables)
   - [3.9 Multi-Attribute Memo](#39-multi-attribute-memo)
4. [How to Interpret the Results](#4-how-to-interpret-the-results)
   - [4.1 Poolability Table](#41-poolability-table)
   - [4.2 Stability Table](#42-stability-table)
   - [4.3 Plots](#43-plots)
   - [4.4 Stability Analysis Problems tab](#44-stability-analysis-problems-tab)
5. [Key Conventions & Assumptions](#5-key-conventions--assumptions)
6. [JMP Alignment Notes](#6-jmp-alignment-notes)
7. [TODO / Roadmap](#7-todo--roadmap)

---

## 1. Quick Start

1. **Upload** a CSV or Excel file.
2. The app **auto-detects** the time and batch columns.
3. Pick the **response variable(s)** — one or more attributes (e.g. Assay %,
   Karl-Fischer %). Results are reported in the order selected.
4. (Optional) Pick **poolability** and **non-poolability** factors.
5. Choose the **batch-unit mode**, optionally a shelf life, and the **spec side
   + LSL/USL for each selected response**.
6. Click **Run Stability Analysis**. Poolability is optional and can be run first.

> **Minimum to run stability:** at least one response + time + batch.
> Everything else is optional.

---

## 2. User Inputs

| Input | Required | Purpose |
|---|---|---|
| **Upload CSV/Excel** | Yes | Source data (`.csv`, `.xls`, `.xlsx`). |
| **Response variable(s)** | Yes | One or more numeric attributes to model over time. Text and `0` are treated as missing. Every analysis runs once per response, in selection order. |
| **Non-poolability factor(s)** | No | Factors that always define separate analysis groups (e.g. storage condition, package). |
| **Poolability factor(s)** | No | Factors tested for pooling (e.g. strength, dosage). Pooled if slopes don't differ. |
| **Run Poolability Assessment** | No | Runs Phase 2. Optional; if run, its decisions split non-poolable factors in Phase 3. |
| **Specification limits** (per response) | Yes | `Two-sided`, `Upper only`, or `Lower only`, chosen **separately for each selected response**. Controls which confidence limit is "worst" and the `z`/`t` multipliers. |
| **Batch unit mode** | Yes | `Batch only` (**default**) = batch column alone. `Nested` = batch crossed with pooled factors (matches JMP `Batch[factors]`). |
| **Shelf life** | No | Projection horizon. Blank ⇒ `max(observed time) + 12`. |
| **Lower / Upper spec limit (LSL/USL)** (per response) | No | Entered in each response's own spec block. If provided, drawn as dotted reference lines on that response's plots. |
| **Run Stability Analysis** | Yes | Runs Phase 3 (the main analysis). |

**Auto-detection rules:** the **time** column is the first column whose name
contains "time". The **batch** column is the first whose name contains
**"batch"**, or **"lot"** at the start of a word — both labels are used across
sites, so `Batch`, `BatchID`, `Lot`, `LOT_ID`, `Lot Number` and `LotNumber` are
all recognised. All matching is case-insensitive. "lot" is anchored to a word
start so column names that merely contain the letters — `Pilot`, `Plot`,
`Slot`, `Ballot`, `Aliquot` — are **not** picked up.

**Several batch/lot columns:** the **first in column order** is used, the
sidebar's *Detected columns* box lists every candidate, and Data Preview shows
an amber warning naming the one in use. The others stay available as ordinary
response or factor variables.

All remaining columns are candidates for the response and factors.

---

## 3. What the App Does

### 3.1 Data Reading & Preprocessing

- Reads CSV via `read.csv` or Excel via `readxl::read_excel` (original column
  names preserved, including spaces and `%`).
- Detects the batch column from a **"batch" or "lot"** name; with more than one
  candidate the first is used and a warning names it (see the auto-detection
  rules in §2).
- Coerces **time → numeric**, **batch → factor**, **selected factors → factor**.
- Coerces the **response → numeric**; any text or `0` becomes `NA` (a banner
  reports how many values were dropped).
- The **Data Preview** tab shows a **batch inventory** (below) and the first 10
  rows of the data with centered headers.

**Batch inventory by storage duration.** Data Preview shows a summary table
per selected response, laid out like *"Table 1: Summary of number of stability
batches"* in the house shelf-life reports: one row per factor-level
combination (the non-poolable factors, then the poolable ones), one count
column per distinct **total storage duration**, a row `Total`, a
`Total (<factor>)` block subtotal when two or more factors are selected, and a
closing `Total` row. A batch is placed in the column of its **last timepoint
with a usable value for that response**, and cells count **batches, not
observations** (`-` for none).

Only batches with at least 3 distinct timepoints are counted, so the totals agree
with `n_batches` in the stability results; when some batch falls short, a
trailing `Excluded (<3 pts)` column accounts for it. With factors selected a
batch is counted once per combination it appears in — the nested batch unit —
so the grand total is batch units, not distinct batch IDs.

### 3.1a Analysis Eligibility (applies to BOTH phases)

Two rules decide what is analysed at all. They are defined once and applied by
**both** the poolability and the stability engine, so the two phases always
operate on exactly the same batches — a poolability decision can never rest on
data the stability fit excludes.

1. **A batch unit needs at least 3 distinct usable timepoints.** A row is
   usable only when response, time and batch are all non-missing (remember text
   and `0` in the response become `NA`). Batch units measured at fewer than 3
   **distinct** timepoints are dropped — too few timepoints to estimate a
   trend.

   > **Distinct timepoints, not rows.** Replicate measurements at the same
   > timepoint add rows but no trend information. A unit measured twice at each
   > of two timepoints has 4 rows yet only 2 timepoints; fitting a slope
   > through it yields a near-zero residual variance (exactly zero when the
   > replicates are identical), hence a near-zero slope SE, a p-value close to
   > 0 and a collapsed confidence band — which would then drive the poolability
   > decision and the worst-batch choice on essentially no information.
2. **A factor-level combination then needs at least 3 batch units.** Counted
   *after* rule 1, so a combination with 3 batches loses its eligibility if one
   of them was dropped for having too few points. Combinations below the
   threshold are **not analysed at all**.

**"Batch unit" follows the batch-unit mode** (§2): the batch column alone in
`Batch only` mode, or the batch crossed with the pooled poolability factors in
`Nested` mode — so in nested mode one physical batch measured in two packages
counts as two batch units.

**Which cells are checked.** Every cell that would actually be modelled: each
non-poolable factor-level combination, *and* each sub-group produced when a
poolability factor turns out not poolable inside it. A split piece that falls
below 3 batch units is dropped even when its parent combination had enough:

```
Condition=E (5 batch units)        -> analysed
  split by Package (not poolable):
    E | Blister (3 batch units)    -> analysed
    E | Bottle  (2 batch units)    -> NOT analysed
```

**Nothing disappears silently.** Data Preview shows an amber note listing the
batches dropped by rule 1 and the combinations dropped by rule 2 with their
batch-unit counts. The Poolability and Stability tables keep a row for each
dropped combination, carrying no statistics and a note that reads
*"Not analysed: k batch unit(s) after dropping batches with <3 timepoints; 3
required."* Those combinations produce no trend plot.

> With no factors selected, the data form the single combination `ALL`, which
> likewise needs 3 batch units — consistent with ICH Q1E expecting at least
> three batches.

### 3.2 Poolability Assessment (Phase 2)

Tests whether each poolability factor's **degradation slope** is the same across
its levels, so levels can be combined.

- **Engine:** `lmerTest::lmer` (REML), Type III tests, Kenward-Roger denominator
  degrees of freedom, and sum-to-zero (effect) coding — chosen to match JMP Fit
  Model (Standard Least Squares, REML).
- **Fixed effects:** `response ~ Time * pf1 * pf2 * …` (full factorial).
- **Random effects:** batch nested in the poolability cell, as two independent
  components — a random intercept `(1 | Batch[factors])` and a random Time slope
  `(0 + Time | Batch[factors])` — mirroring JMP's `Batch[…]` and
  `Batch*Time[…]`.
- **Fixed significance level: α = 0.05.**
- **Decision per factor:** if `p(Time × factor) > 0.05` the factor is
  **poolable** (slopes don't differ); if `≤ 0.05` it is **not poolable** and is
  analyzed separately in Phase 3.
- The model is fit **separately within each non-poolable group**. Factors with a
  single level inside a group are reported as "not testable" rather than failing.
- **Eligibility (§3.1a) applies here too:** batch units with fewer than 3 usable
  points are dropped (recorded in `model_status`), and a group with fewer than 3
  surviving batch units is not assessed. This keeps Phase 2 and Phase 3 on the
  same batches.

### 3.3 Stability Analysis (Phase 3)

Phase 3 runs **independently** of poolability (it only needs response + time +
batch). If a poolability assessment exists, its decisions are used to split
non-poolable factors.

**Analysis groups** are formed by:
1. The non-poolability factor combinations (always split), **then**
2. Any poolability factor found **not poolable** in that group (split), while
   poolable factors are **pooled** into the batch unit.

Each resulting group is then subject to the **eligibility rules in §3.1a** —
fewer than 3 surviving batch units and the group is reported as not analysed.

**Batch unit.** `Batch only` (the **default**) uses the batch column alone as the
trend unit. In `Nested` mode the trend unit is instead the batch crossed with the
pooled poolability factors (`batch / pf1 / …`), so batches from different factor
levels stay distinct — this matches JMP's `Batch[factors]`. Switch to `Nested`
when you need the JMP-aligned nesting.

**Batch-count-based α** (Phase 3):

| Batches | α |
|---|---|
| `< 5` | 0.25 |
| `5–9` | 0.20 |
| `10–19` | 0.13 |
| `≥ 20` | 0.066 |

**Model-selection decision tree** (per group):

```
additive    : response ~ batch + time
interaction : response ~ batch + time + batch:time
p_slope = anova(additive, interaction)          # do slopes differ?

if p_slope <= alpha:                             # Branch A
    -> separate slope, separate intercept
    -> select worst batch (see 3.4)
else:                                            # Branch B (slopes poolable)
    common  : response ~ time
    p_intercept = anova(common, additive)        # do intercepts differ?
    if p_intercept <= alpha:
        -> common slope, separate intercept (response ~ batch + time)
    else:
        -> common slope, common intercept  (response ~ time)
```

A single-batch group is fit directly as `response ~ time`.

### 3.4 Worst-Batch Selection

Only when **slopes are not poolable**. Every estimable per-batch slope and its
**spec-aware confidence limit** is ranked worst-first (no p-value pre-filter),
then the **kth-worst** batch is taken by an order statistic:

| Batches | Order statistic |
|---|---|
| `< 8` | 1st worst |
| `8–12` | 2nd worst |
| `13–22` | 3rd worst |
| `≥ 23` | 4th worst |

Ranking by spec side: **upper** spec ⇒ most-positive upper CI; **lower** spec ⇒
most-negative lower CI; **two-sided** ⇒ largest `max(|lower|, |upper|)`.

The slope confidence-limit margin is spec-aware to match JMP/ICH Q1E:
two-sided uses `qt(0.975, df) × SE`; one-sided uses `qt(0.95, df) × SE`.

### 3.5 Proposed Spec Limits & Degradation

For every group the app reports the initial values and projects limits to the
shelf life using the slope confidence limits and the model RMSE:

$$z_\alpha = \begin{cases} 1.96 & \text{two-sided} \\ 1.645 & \text{one-sided} \end{cases}$$

$$\text{degradation} = (\text{worst-case slope CI}) \times \text{shelf life}$$

$$\text{proposed LSL} = \text{value}_{T0,\min} + \min(0,\ \text{slope CI}_{\text{lower}}) \times \text{shelf life} - z_\alpha \cdot \text{RMSE}$$

$$\text{proposed USL} = \text{value}_{T0,\max} + \max(0,\ \text{slope CI}_{\text{upper}}) \times \text{shelf life} + z_\alpha \cdot \text{RMSE}$$

The worst-case slope CI is the upper limit for an upper spec, the lower limit for
a lower spec, and the larger-magnitude limit for a two-sided spec.

**Slope-significance treatment (ICH Q1E).** When the slope is not significant
(p > 0.05) the slope and slope SE are treated as zero for the primary
`proposed_LSL`, `proposed_USL`, `degradation`, `LIRL` and `UIRL` columns —
the projected limits then reduce to `value_T0 ± z_alpha·RMSE` and the IRL to
`LSL/USL ± z_alpha·RMSE`. Companion columns with a `_signif` suffix
(`proposed_LSL_signif`, `proposed_USL_signif`, `LIRL_signif`, `UIRL_signif`)
always use the fitted slope regardless of significance, so both projections
are available side-by-side. When the slope **is** significant, primary and
`_signif` values are identical.

### 3.6 Crossing Time & Internal Release Limits

**Expected crossing time (`crossing_time`)** is the ICH Q1E shelf-life estimate:
the earliest time at which the selected model's confidence band reaches the spec
limit (upper band vs USL, lower band vs LSL, or the earlier of the two for a
two-sided spec). It is found on a fine grid then refined with `uniroot`.

The value is reported **however far beyond the shelf life it falls** — there is
no horizon threshold that blanks a late crossing. The grid is dense over
`[T0, 3 × shelf life]`, where crossings normally occur, then continues on a
geometric grid out to 100 shelf lives. Because a confidence band **widens** with
time, a flat or even improving trend still reaches the limit eventually, so such
groups now report a large crossing time instead of a blank. `crossing_time` is
blank only when the relevant spec limit was not supplied, when the group has no
fitted model, or in the rare case that the band has still not reached the limit
by 100 shelf lives (a numeric bound, not a reporting threshold).

For **CSCI / CSSI** the pooled model's
band is used; for **SSSI** each batch's **own individual regression** is used and
the **earliest** crossing across batches is reported — matching JMP's per-batch
shelf-life estimation for the not-poolable case.

**Internal Release Limits (`LIRL` / `UIRL`)** are the release values that keep the
shelf-life projection within spec, using the same `z_alpha` multiplier as the
proposed spec limits (1.96 two-sided, 1.645 one-sided):

- Degradation-facing side (the trend moves toward that limit):

$$\text{LIRL} = \text{LSL} - \text{slope}\cdot L + z_\alpha\sqrt{\text{RMSE}^2 + (\text{SE}_{\text{slope}}\cdot L)^2}\quad(\text{declining})$$

$$\text{UIRL} = \text{USL} - \text{slope}\cdot L - z_\alpha\sqrt{\text{RMSE}^2 + (\text{SE}_{\text{slope}}\cdot L)^2}\quad(\text{increasing})$$

- Away side (the trend moves away from that limit): analytical buffer only —
  `LIRL = LSL + z_alpha·RMSE`, `UIRL = USL − z_alpha·RMSE`.

`L` is the shelf life. Each limit is reported only when its spec value is
provided. For SSSI the pooled RMSE/df are used (consistent with the reported slope
statistics).

### 3.7 Trend Plots

One plot per analysis group, styled to match JMP's stability graphs: observed
points drawn as **hollow markers** in a saturated **red / green / blue** palette
(one colour *and* a distinct marker shape per batch unit, both recycled past ten
batches), the fitted line (one dark-grey line for a pooled common-slope /
common-intercept model; parallel or separate coloured lines when batches keep
their own intercept or slope), and a shaded **fit ± SE** band (a single grey band
for the pooled case, per-batch coloured bands otherwise). The panel is a bordered
white `theme_bw` with a light grid, and the colour + shape scales are merged into
one right-hand **Legend** whose keys show the line-plus-marker glyph.

**Two line types, one per batch colour.** A thin **solid** line joins each
batch unit's **observed** points in time order, so the points belonging to one
batch can be traced by eye; the heavier **fitted** line is straight, which keeps
the two distinguishable even in the same colour. Where a batch has replicate
measurements at the same timepoint, the connector passes through their mean —
joining the raw replicates would make it jump vertically at every such timepoint
and destroy the trace — while **every individual point is still plotted,
unaveraged**. A batch seen at a single timepoint gets no connector (there is
nothing to join). For SSSI groups each batch's band comes from its own individual
regression (matching the crossing time). The fit is projected from `0` to the
shelf life. **All plots share the same x- and y-axes** for direct comparison.

**How the shared y-axis is chosen.** From the observed points, the fitted lines
and the spec limits (plus 5%) — deliberately **not** the confidence-band edges.
A band fans out toward the projection horizon, and one wide band would
otherwise stretch the axis for every plot and squeeze the data into a thin
strip. Bands are allowed to run off the top or bottom of the panel, clipped by
`coord_cartesian()` without any data being dropped. The result keeps every
datapoint, both spec limits and each trend line on screen at a readable scale;
a fitted line that projects past a limit still remains visible.

**Reference limits.** LSL/USL appear as **firebrick** dotted lines when
provided, and an optional toggle overlays each group's LIRL/UIRL as **green**
dotted lines. Both kinds run the *same* span — from **T0 (x = 0)** to the right
edge of the shared x range — so neither can be mistaken for the other, and each
line is labelled with its value to **one decimal place** (`USL = 110.0`,
`UIRL = 109.0`, …). The **"Label limit lines with their values"** toggle (on by
default) controls those text labels only — unchecking it keeps the dotted lines
but hides the `USL = …` / `LIRL = …` text for a cleaner plot.

Labels are left-aligned at `x = 0`, clear of the y axis, and sit on opposite
sides of their lines so a spec label can never collide with its matching
release limit even when the two values are nearly identical:

| Limit | Label side |
|---|---|
| **USL** | above its line (outer) |
| **UIRL** | below its line (inner) |
| **LIRL** | above its line (inner) |
| **LSL** | below its line (outer) |

Each label carries a translucent white backdrop, since the inner labels land in
the densest part of the plot at T0. Each plot downloads as a PNG, or all plots
together as a ZIP.

### 3.8 Multiple Response Variables

Several attributes can be analysed in one run. The response picker is
multi-select, and the **selection order is the report order** everywhere.

- **Each response is analysed independently.** Poolability and stability run
  once per response, each with that response's own spec side and limits and its
  own poolability summary for factor splitting. Nothing is pooled *across*
  responses, and no statistical rule changes: a single-response run gives
  exactly the results it always did.
- **Isolation of failures.** A response that fails validation (e.g. a
  wrong-side spec limit) reports its message in its own section; the remaining
  responses are analysed and displayed normally. The status line reads
  "completed for *k* of *n* responses".
- **Sequential display.** Both tabs render one block per response —
  "Response *i* of *n*: &lt;attribute&gt;" — carrying that response's decision
  summary and ANOVA (Poolability), or summary table, SSSI per-batch detail and
  trend plots (Stability), each with its own downloads.
- **Plot axes are shared within a response, not across responses**, since
  attributes have different units and ranges.
- **Runtime scales with the number of responses** (the mixed-model fit with
  Kenward-Roger degrees of freedom is the slow step); a progress bar names the
  attribute currently being fitted.
- **Data Preview** reports the response-coercion warning and the
  "fewer than 3 distinct timepoints" note per response, because which batches fall
  below three usable points depends on that response's own missing values.

**Downloads.** Per response: its stability table (CSV), each SSSI group table
(CSV), all its SSSI tables (ZIP), each plot (PNG) and all its plots (ZIP). With
two or more successful responses, three extra buttons appear at the top of the
Stability tab: all stability tables as **one CSV with `Attribute` as the first
column**, all SSSI tables as one ZIP, and all plots as one ZIP (both with
response-prefixed file names).

### 3.9 Multi-Attribute Memo

The Word memo covers **every included attribute in one document**. Memo-level
content appears once — header, Executive Summary, Background, Data Handling
(Table 1: batches), Methodology, Conclusions, References and the landscape raw
-data appendix — and the **Results** block repeats per attribute:

```
Results
  Results — Assay %
    Table 2: Poolability assessment results for Assay %.
    Table 3: Summary of stability analysis results for Assay %.
    Figures — Assay %            (one per analysis group)
    <closing sentence for Assay %>
  Results — Karl-Fischer %
    Table 4: Poolability assessment results for Karl-Fischer %.
    Table 5: Summary of stability analysis results for Karl-Fischer %.
    Figures — Karl-Fischer %
    <closing sentence for Karl-Fischer %>
```

Tables are numbered **sequentially** across the blocks, with the attribute
named in each caption; a poolability table is only numbered for attributes that
actually have one. The generated Results prose references that attribute's own
table numbers.

On the **Generate Report** tab: *Attributes in this memo* lists every response
that produced results, pre-ticked — untick one to leave it out of the memo
without re-running the analysis. Memo-level narrative fields (purpose,
executive summary, background, data handling, methodology, conclusion) are
shared and seeded as before; the **Results intro** and a **closing sentence**
are per attribute and, left blank, fall back to the text generated for that
attribute. The live preview mirrors the downloaded file, including per-attribute
figures.

With a single response selected, the memo layout is unchanged from before:
Table 1/2/3, no per-attribute headings.

---

## 4. How to Interpret the Results

### 4.1 Poolability Table

| Column | Meaning |
|---|---|
| `group` | Non-poolable group (or `ALL`). |
| `n` | Complete rows used. |
| `model_status` | `OK`, or a note about dropped single-level factors / fit issues. |
| `p(Time × <factor>)` | Slope-homogeneity p-value for that factor. **> 0.05 ⇒ poolable.** |
| `p(Time × all factors)` | Highest-order Time interaction (when ≥ 2 testable factors). |
| `poolable` | `TRUE` if no factor's interaction is significant. |
| `not_poolable_terms` | Factors that must be analyzed separately. |
| `dropped_factors` | Single-level factors not testable in this group. |

The **Full ANOVA table** shows every model term with numerator/denominator DF,
F-value, and p-value for traceability.

**Downloads (CSV).** Each table has its own button — *Download decision summary
(CSV)* and *Download ANOVA table (CSV)* — exporting that response's table at
full precision (the 4-dp rounding on the ANOVA display is presentation only),
named `poolability_summary_<response>_<date>.csv` /
`poolability_anova_<response>_<date>.csv`. With two or more responses, two
extra buttons at the top of the tab bundle **all responses into one CSV per
table type**, with `Attribute` as the first column.

### 4.2 Stability Table

| Column | Meaning |
|---|---|
| `analysis_group` | Group label (non-poolable combination, optionally split). |
| `n_batches`, `n` | Batch units and observations used. |
| `alpha` | Batch-count-based α applied to this group. |
| `p_slope` | Slope-difference p-value (`additive` vs `interaction`). |
| `slopes_poolable` | Whether slopes were pooled. |
| `p_intercept` | Intercept-difference p-value (`common` vs `additive`). |
| `intercepts_poolable` | Whether intercepts were pooled. |
| `model_code` | Chosen model: `CSCI`, `CSSI`, or `SSSI` (no SSCI is produced). |
| `worst_batch`, `order_k` | Selected batch and the order statistic used (SSSI only). |
| `intercept` | Fitted value at time 0 (mean across batches for CSSI, worst batch for SSSI). |
| `slope`, `slope_SE`, `slope_p` | Degradation rate, its SE, and p-value. |
| `slope_CI_lower`, `slope_CI_upper` | Spec-aware slope confidence limits. |
| `rmse` | Residual standard error of the selected model. |
| `df` | Residual DF behind the reported slope statistics (`n−2` CSCI, `n−(k+1)` CSSI, `n−2k` SSSI). |
| `crossing_time` | Earliest time the confidence band reaches the spec limit (see §3.6), reported however far beyond the shelf life it falls; blank only when no relevant limit was given or the group was not analysed. |
| `value_T0_min`, `value_T0_max` | Min/max observed response at the first timepoint. |
| `value_shelf` | Projected value at shelf life = `intercept + shelf_life × slope`. |
| `value_shelf_lower`, `value_shelf_upper` | Same, using the lower / upper 95% CI slope. |
| `shelf_life`, `z_alpha` | Projection horizon and the spec-side multiplier. |
| `degradation` | Worst-case slope CI × shelf life. |
| `proposed_LSL`, `proposed_USL` | Projected specification limits (see §3.5); zeroed slope when p > 0.05. |
| `proposed_LSL_signif`, `proposed_USL_signif` | Same, always assuming significant slope (see §3.5). |
| `LIRL`, `UIRL` | Internal release limits (see §3.6); zeroed slope when p > 0.05. |
| `LIRL_signif`, `UIRL_signif` | Same, always assuming significant slope. |
| `note` | Splitting and worst-batch notes. |

The full `selected_model` description (e.g. "common slope, common intercept
(response ~ time)") is retained in the underlying data and the report memo, but
hidden from the table since `model_code` conveys it.

**Reading a row:** `model_code` tells you whether batches were combined; `slope`
(with its CI) is the degradation rate that drives the projection; `worst_batch`
flags the limiting batch when slopes differ; `crossing_time` is the ICH Q1E
shelf-life estimate; `proposed_LSL`/`proposed_USL` are the shelf-life-projected
limits (with the `z·RMSE` buffer); and `LIRL`/`UIRL` are the internal release
limits.

**Per-batch detail (SSSI).** For separate-slope groups a secondary table lists
every batch as though it were the selected one — batch-specific slope/intercept
with the **pooled** SE/CI/RMSE/df, plus degradation, proposed limits, projected
values and IRL — with each batch's own `n` and individual `crossing_time`, sorted
by slope (desc), then p-value (asc), then crossing time (desc). A group selector
appears when more than one SSSI group exists.

**Downloads (CSV).** *Download this stability table (CSV)* below each response's
summary exports that response's analysis summary — full precision, and including
the long `selected_model` text that the on-screen table hides, for traceability
(`stability_table_<response>_<date>.csv`). Below the per-batch detail there is
**one button per separate-slope group** (`sssi_batch_table_<response>_<group>.csv`);
when a response has more than one SSSI group, an extra ZIP button bundles that
response's group CSVs. Buttons appear only after an analysis has run, and the
SSSI buttons only where at least one SSSI group exists. Cross-response bundles
are described in §3.8.

### 4.3 Plots

Use the shared axes to compare degradation across groups at a glance. A steeper
fitted line means faster change; a wider SE band means more uncertainty. Where the
fitted line (or band) crosses an LSL/USL dotted line indicates approximately when
a group approaches the limit within the projection horizon (the numeric value is
the `crossing_time` column). An optional toggle overlays each group's internal
release limits (LIRL/UIRL) as **green** dotted lines. Every reference line is
labelled with its value to one decimal place, spec limits labelled outside the
line (USL above, LSL below) and release limits inside it (UIRL below, LIRL
above) — see §3.7.

### 4.4 Stability Analysis Problems tab

A **diagnostics-only** tab. It changes nothing: the Stability tab, its
downloads and the Word memo keep reporting the unfiltered values, including a
`crossing_time` of 0 when one arises. All of its logic lives in
`R/problems.R`, separate from the analysis engine.

**What it flags.** For a separate-slope (SSSI) group the crossing time is the
**earliest across batches**, each from its own individual regression. A batch
measured at exactly 3 timepoints has 3 observations and 2 parameters, so its
own regression has **residual df = 1**, where `qt(0.975, 1) = 12.71` against
2.78 at df = 4. Its band can be several response units wide and already reach a
spec limit at T0, collapsing the group's crossing time towards 0 on almost no
information. The tab lists every group whose reported crossing time is governed
by a batch with residual df < 2 **and** whose value would change once such
batches are set aside.

**What it shows.** When a run is clean:
*"No issues encountered in this run."* Otherwise, per response:

- an explanation of what was found, why it matters and what the resolution does;
- a **stability table for the affected groups only**, with `crossing_time`
  holding the resolved value, `crossing_time_as_reported` holding the value the
  Stability tab shows, and `governing_batch` / `governing_batch_n` /
  `governing_batch_df` / `excluded_batches` naming the diagnosis (CSV download
  included);
- the affected groups redrawn with **every batch still on the plot** — only the
  thin batches' **confidence bands** are withheld — titles unchanged and the
  basis stated in a two-line caption (PNG download included).

**Why the bands, and only the bands, come off the plot.** A thin batch's *data*
are unremarkable; it is its **interval** that reaches the spec limit at T0 and
drags the crossing time to 0. So the plot keeps every batch's observations and
fitted line — no data is hidden from a diagnostic view — and suppresses exactly
what the resolution ignores. Those batches are marked
`[band not drawn, df=1]` in the legend, because a band-less line must not be
read as a *precise* one: its interval is the widest of all (`t = 12.71` at
df = 1 against 2.78 at df = 4), which is the very reason it is excluded from
the earliest-crossing calculation. The band is suppressed by collapsing it onto
the fitted line, so nothing is refitted here either.

**Nothing is refitted.** Each batch's own crossing time is already in the SSSI
per-batch table and each batch's own line and band are already in the group's
plot spec, so the tab is a filter over results you have already seen; a batch's
own residual df is its observation count minus 2. Shared axes, spec limits and
IRLs carry over unchanged, so a problem plot is directly comparable with the
Stability tab's version of the same group.

> The tab does **not** decide which basis is right. Compare the two crossing
> times and state in the memo which one supports the shelf-life claim.

---

## 5. Key Conventions & Assumptions

- **Response cleaning:** text and `0` are treated as missing.
- **Small-batch drop:** after missing values are removed, batch units with fewer
  than 3 points in the selected configuration (nested or batch-only) are dropped
  before modeling; the dropped batches are listed in the group's `note`, and the
  **Data Preview** tab reports them up front (or confirms all batches have ≥3
  points) once a response variable is selected.
- **Two significance levels:** Phase 2 is fixed at **α = 0.05**; Phase 3 is
  **batch-count-based** (0.25 → 0.066).
- **Spec-side awareness** flows through worst-CI selection, the slope CI margin
  (`qt`), the proposed-limit buffer (`z_α`), the crossing-time band, and the IRL
  buffer (`z_α`).
- **Spec concordance gate:** a wrong-side or inverted (`USL ≤ LSL`) spec limit
  blocks the run; a missing matching limit only warns.
- **Shelf life** defaults to `max(observed time) + 12` when left blank.
- **Decoupled stages:** stability runs without poolability; poolability only
  refines the grouping when it has been run.

## 6. JMP Alignment Notes

- Poolability uses REML, Type III tests, Kenward-Roger DF, and effect coding to
  mirror JMP Fit Model. Reported variance components may differ slightly because
  this app constrains them to be non-negative, whereas JMP's NoBounds option
  allows negative estimates; **poolability decisions remain equivalent**.
- `Nested` batch-unit mode reproduces JMP's `Batch[factors]` random effect, which
  is required to match JMP slopes and model selection.
- One-sided specs use `z_{0.95}` = 1.645; two-sided use `z_{0.975}` = 1.96.
  Both proposed limits and IRL use the normal quantile (`qnorm`), not `qt`.

## 7. TODO / Roadmap

Planned enhancements, roughly in priority order.

- [ ] **Download results as `.csv` / `.xlsx`.** Stability summaries, SSSI
  per-batch tables and both poolability tables export as CSV per response,
  plus all-response CSV/ZIP bundles — see §3.8, §4.1 and §4.2. Still to do: an
  `.xlsx` variant.
- [x] **True shelf-life estimation (ICH Q1E crossing).** Reported as the
  `crossing_time` column — the time the confidence band reaches the spec limit
  (SSSI uses per-batch individual regressions, matching JMP). See §3.6.
- [ ] **Propagate the new columns into the Word memo.** Surface `crossing_time`,
  `df`, `model_code`, IRL, and the projected values in `R/report.R`.

### Nice-to-have

- [x] **Formatted report / stats memo.** Generate a Word memo (with live HTML
  preview) from the results via `officer` + `flextable` — see the
  **Generate Report** tab (What's New, above).
- [x] **Multi-response analysis.** Runs the workflow over several attributes in
  one pass, reported sequentially and combined into one memo — see §3.8/§3.9.
- [ ] **Narrow (long) table format support.** Accept narrow input in addition
  to the current format.
