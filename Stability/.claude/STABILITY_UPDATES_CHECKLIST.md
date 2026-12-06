# Stability App — Updates Checklist

Workflow: one update at a time → user tests & approves → check off, commit, push → next.

- [x] **0. Setup** — add `CLAUDE.md` and `.claude/` to `.gitignore`; create this checklist. *(local only, not committed)*
- [x] **1. Spec-side ↔ limit concordance check** — validate LSL/USL vs selected spec side before Phase 3 runs. *(block: wrong-side limit, USL≤LSL; warn: missing matching limit; two-sided = no requirement)*
- [x] **2. Expected crossing time** — time the selected model's confidence band first reaches the spec limit (ICH Q1E), added to the stability table. *(SSSI uses per-batch individual regressions, earliest crossing, matching JMP; shared band helper; plot band matches. Verified vs JMP: HMW/Process J ≈41.)*
- [x] **3. Residual DF column** — add degrees of freedom of the selected model to the stability table. *(df = residual df behind the reported slope stats: n-2 CSCI, n-(k+1) CSSI, n-2k SSSI.)*
- [x] **4. Model-code abbreviations** — add `model_code` (CSCI / CSSI / SSSI), keep full descriptor; UI legend. *(set per branch; legend also notes crossing_time & df.)*
- [x] **5. Internal Release Limits (LIRL / UIRL)** — computed when the relevant spec limit is provided. *(typed-spec formula: facing side = t·√(RMSE²+(SE·L)²), away side = t·RMSE; t_df; pooled RMSE/df for SSSI. Also: removed selected_model from display (kept in data); added intercept column right before slope.)*
- [x] **6. Secondary per-batch table for SSSI** — all batch models sorted slope↓, p↑, crossing-time↓. *(each row = full "as-if-selected" estimates: pooled SE/CI/RMSE/df, degradation, proposed limits, IRL; individual n & crossing. Group selector when >1 SSSI group.)*
- [x] **7. IRL plot bands (toggle)** — short green dotted segments near T0 for LIRL/UIRL; user toggle. *(checkbox default off; respected on-screen + PNG/ZIP; IRLs sit within LSL/USL so no rescale.)*
- [x] **8. Rounding / display + intercept column** — add intercept; slope/p/SE/rmse/slopeCI 4dp, intercept 2dp, time 1dp, degradation 2dp, IRLs 2dp, spec limits 2dp. *(shared apply_stability_rounding helper; alpha 4dp, z_alpha 3dp, T0 2dp by call. Also added value_shelf / _lower / _upper = intercept + shelf·slope[/95% CI slope].)*

## Rides-along (to confirm)
- [ ] Report memo (`report.R`) propagation of model code + new columns.
- [ ] Shared band/limit helper (groundwork inside #2, reused by #5/#7).
- [ ] README/docs update at the end.

## Decisions log
- (record confirmed decisions per item here as we go)
