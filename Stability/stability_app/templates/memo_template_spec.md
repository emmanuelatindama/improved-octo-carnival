# Stability Memo Template Spec

Source-of-truth layout for the generated Word memo (roadmap steps 2–4, refined in step 11).
Derived from the BMS GPS/MST stability memos in `Documents/completed projects/closed/stability`.
Trimmed per request: **no "earliest crossing time"**, **no IRL sections/tables**.

## Conventions

- `{{manual}}` — placeholder; user types it on the report tab (seeded from data-lock form if uploaded, else a visible placeholder).
- `[[auto]]` — filled automatically from the analysis (stability/poolability summary or the uploaded data).
- Sections marked *(optional toggle)* are off by default; user enables when relevant.
- Model labels: **CSCI** = Common Slope, Common Intercept (fully pooled) · **CSSI** = Common Slope, Separate Intercepts · **SSSI** = Separate Slopes, Separate Intercepts (no pooling).

---

## Memorandum header

```
Memorandum
Global Product Development & Supply
Global Statistics

DATE:                          {{date}}
TO:                            {{to}}
PERFORMED BY:                  {{performed_by}}
VERIFIED BY:                   {{verified_by}}
CC:                            {{cc = "Nagle, Padraic"}}
SUBJECT:                       GPS MST Statistics Memo {{year}} {{product}} {{number}} {{purpose_short}}
```

## Executive Summary

**Product Information**

| Field | Value |
|---|---|
| Generic Name | `{{generic_name}}` |
| Trade Name | `{{trade_name}}` |
| Drug Substance / Drug Product | `{{ds_or_dp}}` |
| Applicable Market | `{{market}}` |
| Applicable Storage Condition | `[[condition(s) from data]]` |
| Applicable Package/Strength | `[[package/strength/dosage from data]]` |

**Requestor Information**

| Field | Value |
|---|---|
| Request Site | `{{request_site}}` |
| Purpose of Request | `{{purpose}}` |

**Source Data**

| Field | Value |
|---|---|
| Type(s) of Data | `{{data_type = "Stability data"}}` |
| Age of Stability Data | `[[max time in data]]` |
| # Stability Lots | `[[n batch units]]` |
| # Release Lots | `{{n_release_lots = "N/A"}}` |

**Summary**

> A statistical analysis was conducted to assess the stability profile of `[[product/strength]]` under `[[condition(s)]]` storage conditions. The analysis `{{supports | does not support}}` `{{a N-month shelf-life}}`. `{{optional scope note}}`

---

## I. Background

> The `{{requesting team}}` requested a statistical analysis to assess the stability profile of `[[product]]` at the `[[condition(s)]]` storage conditions. The purpose of this analysis is to provide statistical support for `{{submission type}}` in `{{markets}}`.

## II. Data Handling

> Table 1 summarizes the batches included in the stability analysis. `{{availability note}}` The quality attributes evaluated include: `[[attribute list]]`.

**Table 1 — batch/lot summary** (auto from uploaded data)

Columns: `Lot` · `Storage period (months)` · `Number of Timepoints` (and/or grouped by `Condition` with counts). All `[[auto]]`.

## III. Methodology

> The stability data summarized in Table 1 was analyzed using analysis of covariance (ANCOVA) for each quality attribute in accordance with STA-SOP-001 "Statistical Analysis of Stability Data".
>
> A full-factorial model including intercept, batch, time, and the batch-by-time interaction was fitted, then reduced by removing nonsignificant terms. Poolability decisions used a significance level of **0.25 for batch-related terms** and **0.05 for all other terms**.
>
> Batch slopes were assessed first; if slopes were common, intercept differences (batch effect) were then tested. Based on these tests, one of the following models was selected:
> - **CSCI**: Common Slope, Common Intercept (fully pooled),
> - **CSSI**: Common Slope, Separate Intercepts,
> - **SSSI**: Separate Slopes, Separate Intercepts (no pooling).
>
> When the slope term was not statistically significant (p > 0.05), indicating nearly steady attribute levels over time, the slope and its standard error were treated as zero, consistent with ICH Q1E and STA-SOP-001.

*(optional toggle)* **α by batch count** (Dong et al. 2018): 3→0.25, 5→0.20, 10→0.13, 20→0.066.
*(optional toggle)* **Order statistic for SSSI representative batch**: 3–7→1st, 8–12→2nd, 13–22→3rd, 23–28→4th.
*(optional toggle)* **Slope Comparability** subsection (stressed vs. unstressed mixed-effects model) — defer to the Comparability app.

## IV. Results

> Table 2 summarizes the results of the stability analysis for `[[product/condition]]`. For each attribute, Table 2 provides the final selected model, parameter estimates, and RMSE.

**Table 2 — stability results** (lean; auto from the stability summary)

| Memo column | Source column ([R/stability.R](../R/stability.R) summary) |
|---|---|
| Attribute | response variable (one per run) |
| Analysis group / condition / package / strength | `analysis_group` (+ factor levels) |
| Model (CSCI/CSSI/SSSI) | mapped from app model decision |
| Slope | `slope` |
| Slope SE | `slope_SE` |
| p-value | `slope_p` |
| RMSE | `rmse` |
| Spec Limits (Lower / Upper) | `lsl` / `usl` inputs |

*(optional columns)* 95% Slope CI (Lower/Upper) → `slope_CI_lower` / `slope_CI_upper`; Proposed limits → `proposed_LSL` / `proposed_USL`; Degradation → `degradation`.

**Figures** — one trend plot per analysis group (`build_stability_plot()`), placed inline or in an appendix.

## V. Conclusions

> The stability analysis `{{supports | does not support}}` `{{a N-month shelf-life}}` for `[[product]]`. `{{caveats — e.g., extrapolation, representativeness}}`

## VI. References

- ICH Q1E Evaluation for Stability Data, Step 4 (2003)
- STA-SOP-001 Statistical Analysis of Stability Data v06
- STA-SOP-028 Setting Statistically based Shelf-Life Specification Limits *(include if proposed limits are reported)*
- Dong et al. Extensions to the ICH Q1E Approach for the Statistical Evaluation of Stability Data for a Large Number of Lots, *Journal of Pharmaceutical Innovation* (2018) 13:69–76.
- Data: `{{data_path}}` · Analysis: `{{analysis_path}}` · Spec limits: `{{spec_source}}`

---

## Slot inventory

**`{{manual}}` placeholders** (names, dates, identifiers, narrative — typed or from data-lock form):
date, to, performed_by, verified_by, cc, year, product, number, purpose_short, generic_name, trade_name, ds_or_dp, market, request_site, purpose, requesting team, submission type, markets, summary finding, conclusion caveats, proposed shelf-life value, n_release_lots, data/analysis/spec paths.

**`[[auto]]` from results/data**:
attribute name(s), storage condition(s), package/strength/dosage, age of data (max time), # stability lots, Table 1 (lots × storage period × #timepoints), model label, slope, slope SE, p-value, RMSE, 95% slope CI, spec limits (if entered), proposed limits, degradation, α and poolability decision, trend plots.

## Notes / known gaps

- **Earliest crossing time** intentionally omitted (user adds manually; tracked as a README to-do).
- **IRL** (STA-SOP-024) intentionally omitted (user computes and inserts if needed).
- App currently analyzes **one response per run** → a multi-attribute memo aggregates multiple runs (future enhancement).
- **Model → CSCI/CSSI/SSSI** mapping to be added when wiring the results table.
