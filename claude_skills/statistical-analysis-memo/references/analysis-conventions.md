# Analysis conventions (what the numbers in the memo mean)

## Stability engine (stability_app, run headlessly)

`run_poolability_analysis(df, response, time_col, batch_col, poolable, nonpoolable, alpha = 0.05, batch_unit_mode = "nested")`
- Groups = every combination of the non-poolable factors (e.g. storage condition × package).
- Within a group, a mixed model with random batch intercept/slope tests each poolable factor's
  factor-by-time interaction (Type III, Kenward–Roger). `p(Time x <factor>) <= alpha` ⇒ not poolable.
- Falls back to fixed effects when the random effects are singular. In that case individual
  factor-by-time terms can become inestimable (p = NA, numDF 0) while the *joint* term
  (`p(Time x all factors)`, reported in `not_poolable_terms` as e.g. "Strength x Dosage") is tested.
  The app's `determine_split_factors()` only looks at individual p-values, so it would **not split**
  — the `run_stability.R` script forces the split by every factor in the joint term and writes
  `pool_summary_<tag>_split_used.csv`. Footnote this (†) in the poolability appendix.

`run_stability_analysis(..., poolability_summary, spec_type, pool_alpha, batch_unit_mode, shelf_life, lsl, usl)`
- Splits each group by the non-poolable factors found above; otherwise pools the levels and treats
  batch × pooled-factor levels as the "batch units" (nested mode; e.g. 3 batches × 2 dosages = 6 units).
- α for batch terms from the batch-unit count: <5 → 0.25, <10 → 0.20, <20 → 0.13, else 0.066.
- Slope poolability tested first, then intercepts: CSCI / CSSI / SSSI. For SSSI the representative
  batch is the order statistic (3–7 units → 1st worst, 8–12 → 2nd, 13–22 → 3rd, 23–28 → 4th):
  report as `SSSI [batch unit]`.
- `value_shelf_lower/upper = intercept + shelf_life × slope CI bound` (the "24-month estimate").
  `proposed_LSL/USL = T0 min/max + min(0,lo)/max(0,hi) × L ∓ z × RMSE` (spec-limit memos).
  z = 1.96 two-sided, 1.645 one-sided; slope CI uses qt(0.975) two-sided, qt(0.95) one-sided.
- Groups with fewer than 3 batch units having ≥ 3 timepoints are "Not analysed" → N/A rows.
- Response values of 0 are not modelled: zero = below reporting limit. Set them to NA before the run
  (impurities). The parent memos show N/A for these attributes and one all-data figure.
- Spec limits passed as `lsl`/`usl` are drawn on every plot as dotted lines labelled with the value
  (requestors ask for numeric limits on figures, not "USL"/"LSL").

### Memo conventions on top of the engine
- p(slope) > 0.05 ⇒ "no significant trend": the slope is treated as zero. Shelf-life memo: estimate =
  intercept, marked `**`. Spec memo: degradation `0.00**`, limits = T0 min/max ∓ z·RMSE.
- Shelf-life memo columns: Attribute | Strength [| Dosage] | Model | Intercept | Slope | Slope SE |
  p-value | RMSE | 95% slope CI lo/hi | 24-month estimate lo/hi | LSL | USL. One-sided attributes
  show "-" in the lower CI, lower estimate and LSL cells.
- Spec memo columns: Model | Slope | SE | p | RMSE | CI lo/hi | Degradation | Proposed LSL | USL.
- Strength/dosage labels: single level `60mg`, `10ct`; pooled `60mg & 120mg`, `10ct & 60ct`.
- Only the conditions in the parent's "Applicable storage condition" are reported (usually 25°C/60%RH
  and 30°C/75%RH); 40°C is analysed and left in the output folder.
- Dose context (titration vs commercial): the highest strength is the commercial dose, lower
  strengths are titration doses, and titration doses are always blister
  ("10T_60mgBottle" = 10 mg blister titration + 60 mg bottle commercial).

## Dissolution risk simulation
- `simdisso(Q, mu, sigmaB, sigmaW, simsiz = 100000, ntabs1 = 6, ntabs2 = 6, ntabs3 = 12, seed = 123456)`
  (DPD Statistics; USP <711> stages: S1 all 6 ≥ Q+5; S2 mean of 12 ≥ Q and none < Q−15;
  S3 mean of 24 ≥ Q, ≤ 2 units < Q−15, none < Q−25). `probs` row = probability of passing *at* each
  stage; `overall prob` = their sum. Stage III values that round to 0.0000 are shown as "-".
- The function does not estimate its inputs. The Domino app estimates them per filtered condition
  with REML `lmer(y ~ 1 + (1|Batch))` on all vessels (timepoints, strengths, packages pooled):
  mu = intercept, sigmaB = batch SD, sigmaW = residual SD. Verified to 4 decimals on study 26-0180.
  Any other grouping (per test run, per timepoint, iid normal) gives different numbers — do not improvise.
- Memo table: Condition | Time | Mean | Std (= √(σB²+σW²)) | P(Stage I) | P(Stage II) | P(Stage III) |
  Overall. "Combined" pools the reported conditions; say which in the text.
- Trend figures: batch means of the Q time point over time, faceted by package × strength, Q line.
