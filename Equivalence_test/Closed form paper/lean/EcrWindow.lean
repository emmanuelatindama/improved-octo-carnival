/-
  Formalization of the deterministic content of the Proposition in
  `REVIEW_ecr_paper.md` §2.1 (peer review of the ECR manuscript).

  Six things are checked here:
    Part 1  the disagreement-window width identity           (review eq. `#dplus`)
    Part 2  the symmetry cancellation that removes the Gaussian (review eq. `#cancel`)
    Part 3  the two composed
    Part 4  the branch structure and the three slopes of the maximisation integrand
            (review eq. `#foc`) — including a machine-checked refutation of the
            review's claim that the objective is convex
    Part 5  the corrected reading of the first-order condition
    Part 6  the σ_p / σ_eff algebra behind §2.1.1's eqs. `#esp`–`#delta0`, added
            after §2.1 was restructured — including the exact difference
            `E[ŜE²] - Var(δ̂)` and the sign rule read off it

  See `README.md` for what is proved and — importantly — what is not.

  Imports are deliberately narrow (four modules, not all of Mathlib) so the file
  loads in a reasonable time.
-/
import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic
import Mathlib.Analysis.Calculus.Deriv.Add
import Mathlib.Analysis.Convex.Function
import Mathlib.Tactic.Linarith

namespace ECR

open MeasureTheory

/-! ## Part 1 — the disagreement window -/

/-- Lower edge of the positive half `D⁺` of the disagreement set. -/
noncomputable def lo (a b : ℝ) : ℝ := max (min a b) 0

/-- Upper edge of the positive half `D⁺` of the disagreement set. -/
noncomputable def hi (a b : ℝ) : ℝ := max a b

/-- **Width identity** (review eq. `#dplus`).  The hypothesis `0 ≤ a` is
essential — it encodes `t_d ≥ 0`, `s ≥ 0` — and the identity is false
without it. -/
theorem width_eq {a b : ℝ} (ha : 0 ≤ a) :
    hi a b - lo a b = |max b 0 - a| := by
  unfold hi lo
  rcases le_total a b with hab | hab
  · have hb : 0 ≤ b := ha.trans hab
    rw [max_eq_right hab, min_eq_left hab, max_eq_left ha, max_eq_left hb,
        abs_of_nonneg (by linarith)]
  · rcases le_total b 0 with hb | hb
    · rw [max_eq_left hab, min_eq_right hab, max_eq_right hb,
          abs_of_nonpos (by linarith)]
      ring
    · rw [max_eq_left hab, min_eq_right hab, max_eq_left hb,
          abs_of_nonpos (by linarith)]
      ring

/-- The same identity in the review's notation, with `a = t_d s`,
`b = Δ - t_e s`. -/
theorem width_eq_thresholds {td te s Δ : ℝ} (htd : 0 ≤ td) (hs : 0 ≤ s) :
    hi (td * s) (Δ - te * s) - lo (td * s) (Δ - te * s)
      = |max (Δ - te * s) 0 - td * s| :=
  width_eq (mul_nonneg htd hs)

/-- **The inner `max` is not cosmetic.**  At `t_d = t_e = s = 1`, `Δ = 1/2`
the true width is `1` while the naive expression `|Δ - (t_d + t_e) s|` — the
one the review states flatly at eq. `#width`, and the one `check_10`'s
`iecr_closed` implements — is `3/2`.  The third conjunct is the one that
carries the point: the two are genuinely unequal, checked by Lean rather than
by the reader. -/
example :
    hi (1 * 1) ((1:ℝ)/2 - 1 * 1) - lo (1 * 1) ((1:ℝ)/2 - 1 * 1) = 1
    ∧ |(1:ℝ)/2 - (1 + 1) * 1| = 3/2
    ∧ hi (1 * 1) ((1:ℝ)/2 - 1 * 1) - lo (1 * 1) ((1:ℝ)/2 - 1 * 1)
        ≠ |(1:ℝ)/2 - (1 + 1) * 1| := by
  unfold hi lo; norm_num

/-! ## Part 2 — the cancellation that removes the Gaussian -/

/-- `∫_{D⁺} [f x + f (-x)] dx = |D⁺|` for any `f` with `f z + f (-z) = 1`.
No integrability hypothesis is needed: the integrand *is* the constant `1`. -/
theorem symm_cancel {l h : ℝ} (f : ℝ → ℝ) (hf : ∀ z, f z + f (-z) = 1) :
    (∫ x in l..h, (f x + f (-x))) = h - l := by
  simp [hf]

/-- The same statement split over the two mirror bands, as the review draws
it.  This form does need integrability. -/
theorem symm_cancel_split {l h : ℝ} (f : ℝ → ℝ) (hf : ∀ z, f z + f (-z) = 1)
    (h1 : IntervalIntegrable f volume l h)
    (h2 : IntervalIntegrable (fun x => f (-x)) volume l h) :
    (∫ x in l..h, f x) + (∫ x in (-h)..(-l), f x) = h - l := by
  rw [← intervalIntegral.integral_comp_neg,
      ← intervalIntegral.integral_add h1 h2]
  simp [hf]

/-! ## Part 3 — the two steps composed

Conditional on `SÊ = s`, the shift-integrated disagreement mass over the
positive band equals the band's width, in the review's closed form.  This is
the core of the Proposition with the Gaussian entering *only* through `hf`.

Still assumed, and NOT proved here (Mathlib has no χ², no Student-t, and no
independence of `δ̂` and `S²`):
  * `δ̂ ⟂ SÊ` and `δ̂ ~ N(δ, σ_eff²)`;
  * `SÊ = σ_eff √(V/df)` with `V ~ χ²_df`  (the review's Lemma);
  * the finite-range truncation remainder (review: bounded by `|D⁺|Φ((h-U)/σ_eff)`
    — the bound as printed drops the mirror band, see README);
  * the outer averaging over `SÊ`.
-/

theorem inner_integral_eq_width {a b : ℝ} (ha : 0 ≤ a) (f : ℝ → ℝ)
    (hf : ∀ z, f z + f (-z) = 1) :
    (∫ x in (lo a b)..(hi a b), (f x + f (-x))) = |max b 0 - a| := by
  rw [symm_cancel f hf, width_eq ha]

/-- The same, in the review's threshold notation: the conditional
disagreement mass is `|max (Δ - t_e s) 0 - t_d s|`, eq. `#dplus`. -/
theorem inner_integral_eq_width_thresholds {td te s Δ : ℝ}
    (htd : 0 ≤ td) (hs : 0 ≤ s) (f : ℝ → ℝ) (hf : ∀ z, f z + f (-z) = 1) :
    (∫ x in (lo (td * s) (Δ - te * s))..(hi (td * s) (Δ - te * s)),
        (f x + f (-x)))
      = |max (Δ - te * s) 0 - td * s| :=
  inner_integral_eq_width (mul_nonneg htd hs) f hf

/-! ## Part 4 — the maximisation

`g td te s` is the integrand of the review's objective
`N(Δ) = E|max(Δ - T_e, 0) - T_d|`, with `T_d = t_d s`, `T_e = t_e s`, and the
expectation taken over `s = SÊ`.  Everything the review's *Maximisation*
paragraph asserts about `N` is read off the pointwise behaviour of `g`, which
is what this section pins down.
-/

/-- The conditional disagreement width as a function of the margin `Δ`. -/
noncomputable def g (td te s Δ : ℝ) : ℝ := |max (Δ - te * s) 0 - td * s|

/-- `g` is exactly the window width of Part 1 — the bridge from the geometry
to the objective being maximised. -/
theorem g_eq_window_width {td te s : ℝ} (htd : 0 ≤ td) (hs : 0 ≤ s) (Δ : ℝ) :
    hi (td * s) (Δ - te * s) - lo (td * s) (Δ - te * s) = g td te s Δ :=
  width_eq_thresholds htd hs

/-- **Branch identity.**  Above the kink `Δ = T_e` the width is `|Δ - W|` with
`W = T_d + T_e`; below it TOST can never pass, and the width is the constant
`T_d`.  The whole maximisation argument is an argument about this function. -/
theorem g_branch {td te s Δ : ℝ} (h : 0 ≤ td * s) :
    g td te s Δ = if te * s ≤ Δ then |Δ - (td + te) * s| else td * s := by
  unfold g
  have hexp : (td + te) * s = td * s + te * s := by ring
  split_ifs with hc
  · rw [max_eq_left (by linarith : (0:ℝ) ≤ Δ - te * s)]
    congr 1
    linarith
  · rw [not_le] at hc
    rw [max_eq_right (by linarith : Δ - te * s ≤ 0), zero_sub, abs_neg,
        abs_of_nonneg h]

/-- **The two branches meet continuously at the kink** — the review's "both
give `T_d`", which is why `N'` carries no boundary term. -/
theorem g_branches_agree_at_kink {td te s : ℝ} (h : 0 ≤ td * s) :
    |te * s - (td + te) * s| = td * s := by
  rw [show te * s - (td + te) * s = -(td * s) by ring, abs_neg, abs_of_nonneg h]

/-- **`g` is NOT convex in `Δ`.**  The review's maximisation paragraph asserts
"`N` is convex and the optimum is the **median** of `W`".  Convexity is a
property of the *restricted* objective `E|Δ - W|`, which `N` equals only where
`P(T_e ≤ Δ) = 1`; the integrand itself is not convex, because its slope runs
`0, -1, +1` (Part 4's three `HasDerivAt` lemmas below).  Explicit witness at
`t_d = t_e = s = 1`: `g 0 = 1`, `g 1 = 1`, `g 2 = 0`, so the midpoint value
exceeds the average of the endpoints. -/
example : g 1 1 1 1 > (g 1 1 1 0 + g 1 1 1 2) / 2 := by
  unfold g; norm_num

/-- The same fact against Mathlib's own `ConvexOn`. -/
theorem g_not_convexOn : ¬ ConvexOn ℝ Set.univ (g 1 1 1) := by
  rintro ⟨-, h⟩
  have hx := h (Set.mem_univ (0:ℝ)) (Set.mem_univ (2:ℝ))
      (by norm_num : (0:ℝ) ≤ 1/2) (by norm_num : (0:ℝ) ≤ 1/2) (by norm_num)
  simp only [smul_eq_mul] at hx
  unfold g at hx
  norm_num at hx

/-- **`g` is 1-Lipschitz in the margin, uniformly in `s`.**  This is the
domination hypothesis that licenses differentiating `N(Δ) = E[g td te SÊ Δ]`
under the expectation — a step the review performs silently. -/
theorem g_lipschitz (td te s Δ₁ Δ₂ : ℝ) :
    |g td te s Δ₁ - g td te s Δ₂| ≤ |Δ₁ - Δ₂| := by
  unfold g
  calc |(|max (Δ₁ - te*s) 0 - td*s|) - (|max (Δ₂ - te*s) 0 - td*s|)|
      ≤ |(max (Δ₁ - te*s) 0 - td*s) - (max (Δ₂ - te*s) 0 - td*s)| :=
        abs_abs_sub_abs_le_abs_sub _ _
    _ = |max (Δ₁ - te*s) 0 - max (Δ₂ - te*s) 0| := by congr 1; ring
    _ ≤ |(Δ₁ - te*s) - (Δ₂ - te*s)| := abs_max_sub_max_le_abs _ _ _
    _ = |Δ₁ - Δ₂| := by congr 1; ring

/-! ### The three slopes

`N'(Δ) = E[∂g/∂Δ]` then reads
`0·P(T_e > Δ) + (-1)·P(T_e < Δ ≤ W) + (+1)·P(W < Δ) = 2P(W<Δ) - P(T_e ≤ Δ)`,
which is the review's eq. `#foc`.  Note the slope sequence `0, -1, +1`: it is
not monotone, hence `g_not_convexOn` above. -/

/-- Below the kink: the width is the constant `T_d`, slope `0`. -/
theorem g_deriv_below_kink {td te s Δ : ℝ} (h : 0 ≤ td * s) (hlt : Δ < te * s) :
    HasDerivAt (g td te s) 0 Δ := by
  refine (hasDerivAt_const Δ (td * s)).congr_of_eventuallyEq ?_
  filter_upwards [isOpen_Iio.mem_nhds (Set.mem_Iio.2 hlt)] with y hy
  have hy' : y < te * s := hy
  unfold g
  rw [max_eq_right (by linarith : y - te * s ≤ 0), zero_sub, abs_neg,
      abs_of_nonneg h]

/-- Between the kink and `W`: the window is closing, slope `-1`. -/
theorem g_deriv_mid {td te s Δ : ℝ} (h1 : te * s < Δ) (h2 : Δ < (td + te) * s) :
    HasDerivAt (g td te s) (-1) Δ := by
  have hexp : (td + te) * s = td * s + te * s := by ring
  have hd : HasDerivAt (fun y : ℝ => (td + te) * s - y) (-1) Δ := by
    simpa using (hasDerivAt_id Δ).const_sub ((td + te) * s)
  refine hd.congr_of_eventuallyEq ?_
  filter_upwards [Ioo_mem_nhds h1 h2] with y hy
  obtain ⟨hy1, hy2⟩ := hy
  unfold g
  rw [max_eq_left (by linarith : (0:ℝ) ≤ y - te * s),
      abs_of_nonpos (by linarith : y - te * s - td * s ≤ 0)]
  ring

/-- Above `W`: the window is reopening, slope `+1`. -/
theorem g_deriv_above {td te s Δ : ℝ} (h : 0 ≤ td * s) (h2 : (td + te) * s < Δ) :
    HasDerivAt (g td te s) 1 Δ := by
  have hexp : (td + te) * s = td * s + te * s := by ring
  have hd : HasDerivAt (fun y : ℝ => y - (td + te) * s) 1 Δ := by
    simpa using (hasDerivAt_id Δ).sub_const ((td + te) * s)
  refine hd.congr_of_eventuallyEq ?_
  filter_upwards [isOpen_Ioi.mem_nhds (Set.mem_Ioi.2 h2)] with y hy
  have hy' : (td + te) * s < y := hy
  unfold g
  rw [max_eq_left (by linarith : (0:ℝ) ≤ y - te * s),
      abs_of_nonneg (by linarith : (0:ℝ) ≤ y - te * s - td * s)]
  ring

/-! ## Part 5 — the first-order condition, corrected

Write `Fw = P(W < Δ*)` and `Fte = P(T_e ≤ Δ*)`.  The review derives
`2 Fw = Fte` (eq. `#foc`) and then reads off `Δ* = med(W)` "whenever
`P(T_e ≤ Δ*) = 1`".  Under the Proposition's own model `SÊ = σ_eff √(V/df)`
with `V ~ χ²_df`, the support of `T_e` is `(0, ∞)`, so `Fte < 1` strictly and
the stated hypothesis is *never* satisfied.  What the condition actually says
is that `Δ*` is the `(1 - ε)/2` quantile of `W`, `ε = 1 - Fte`, hence at or
below `med(W)` — with `ε ≤ 1.2 × 10⁻⁶` on the paper's grid, which is why the
numerics see no difference. -/

/-- `Δ*` is the `(1-ε)/2` quantile of `W`, not its median. -/
theorem foc_quantile {Fw Fte : ℝ} (hfoc : 2 * Fw = Fte) :
    Fw = 1/2 - (1 - Fte)/2 := by linarith

/-- Strictly below the median whenever `T_e` has unbounded support. -/
theorem foc_lt_half {Fw Fte : ℝ} (hfoc : 2 * Fw = Fte) (hFte : Fte < 1) :
    Fw < 1/2 := by linarith

/-- The median characterisation holds *exactly* when the kink is inactive. -/
theorem foc_eq_half_iff {Fw Fte : ℝ} (hfoc : 2 * Fw = Fte) :
    Fw = 1/2 ↔ Fte = 1 := by
  constructor <;> intro h <;> linarith

/-- **What replaces convexity.**  With `N'(Δ) = 2 F_W(Δ) - F_{T_e}(Δ)` and
`F_W(Δ) > 0`, the sign of `N'` is the sign of `2 - r(Δ)`, `r = F_{T_e}/F_W`.
So uniqueness of the stationary point needs `r` strictly decreasing — an
elasticity condition on the law of `SÊ` — not convexity of `N`, which is
false (`g_not_convexOn`). -/
theorem foc_sign {Fw Fte : ℝ} (hFw : 0 < Fw) :
    2 * Fw - Fte = Fw * (2 - Fte / Fw) := by
  field_simp

/-! ## Part 6 — `σ_p` versus `σ_eff` (review §2.1.1, eqs. `#esp`–`#delta0`)

Added after §2.1 was restructured; Parts 1–5 are unchanged by that edit.

Sample sizes are carried as **reals** `m = n_pre`, `n = n_post` with `2 ≤ m`,
`2 ≤ n`, deliberately not as `ℕ`: over `ℕ` the subtraction `m - n` truncates at
zero and `m + n - 2` is not the degrees of freedom, which would make the sign
rule below silently false for `m < n`.

Three quantities, as functions of the group variances `a = σ_pre²`, `b = σ_post²`:

* `sp2  m n a b` — the pooled population variance `σ_p²`, review eq. `#esp`;
* `rms2 m n a b` — `σ_p² (1/m + 1/n)`.  Under `E[S_p²] = σ_p²` — linearity of
  expectation, the single distributional input, and the *only* step of the
  review's eq. `#esp` not formalized here — this is `E[ŜE²]`, whose square root
  is the root-mean-square centring that defines `Δ₀` in eq. `#delta0`;
* `vard m n a b` — `Var(δ̂) = σ_pre²/m + σ_post²/n`, i.e. `σ_eff²`, eq. `#sigeff`.

Nothing below is stated as an expectation.  Mathlib has no χ² and the
distributional half of §2.1 is unformalized (see README); what is checked is the
algebra the review reads off these three definitions, which is exactly the part
that was previously supported only by random sampling. -/

/-- Pooled population variance `σ_p²` (review eq. `#esp`). -/
noncomputable def sp2 (m n a b : ℝ) : ℝ := ((m - 1) * a + (n - 1) * b) / (m + n - 2)

/-- `σ_p²(1/m + 1/n)` — the square of the RMS centring defining `Δ₀`. -/
noncomputable def rms2 (m n a b : ℝ) : ℝ := sp2 m n a b * (1 / m + 1 / n)

/-- `Var(δ̂) = σ_eff²` (review eq. `#sigeff`). -/
noncomputable def vard (m n a b : ℝ) : ℝ := a / m + b / n

/-- **`σ_p²` is a genuine weighted mean of the two group variances**, with the
`df` weights `(m-1)` and `(n-1)` — the review's "the `df`-weighted mean of the
two group variances".  The second component checks the weights sum to `1`. -/
theorem sp2_weights {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) (a b : ℝ) :
    sp2 m n a b = ((m - 1) / (m + n - 2)) * a + ((n - 1) / (m + n - 2)) * b ∧
      ((m - 1) / (m + n - 2)) + ((n - 1) / (m + n - 2)) = 1 := by
  have hd : m + n - 2 ≠ 0 := ne_of_gt (by linarith : (0:ℝ) < m + n - 2)
  refine ⟨?_, ?_⟩
  · unfold sp2
    field_simp
  · field_simp
    ring

/-- **The exact difference** between the RMS centring of `ŜE` and the population
standard error of `δ̂`.  This is the identity stated in review §2.1.1; before
this theorem it was supported only by exact-rational sampling. -/
theorem rms2_sub_vard {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) (a b : ℝ) :
    rms2 m n a b - vard m n a b
      = (m - n) * (m + n - 1) * (a - b) / ((m + n - 2) * m * n) := by
  have hm0 : m ≠ 0 := ne_of_gt (by linarith : (0:ℝ) < m)
  have hn0 : n ≠ 0 := ne_of_gt (by linarith : (0:ℝ) < n)
  have hd : m + n - 2 ≠ 0 := ne_of_gt (by linarith : (0:ℝ) < m + n - 2)
  unfold rms2 vard sp2
  field_simp
  ring

/-- The difference is a **strictly positive multiple** of `(m-n)(a-b)`, which is
what makes the sign rule a statement about pairing rather than magnitude. -/
theorem rms2_sub_vard_sign {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) (a b : ℝ) :
    ∃ c : ℝ, 0 < c ∧ rms2 m n a b - vard m n a b = c * ((m - n) * (a - b)) := by
  have h1 : (0:ℝ) < m + n - 1 := by linarith
  have h2 : (0:ℝ) < m + n - 2 := by linarith
  have h3 : (0:ℝ) < m := by linarith
  have h4 : (0:ℝ) < n := by linarith
  have hm0 : m ≠ 0 := ne_of_gt h3
  have hn0 : n ≠ 0 := ne_of_gt h4
  have hd : m + n - 2 ≠ 0 := ne_of_gt h2
  refine ⟨(m + n - 1) / ((m + n - 2) * m * n), div_pos h1 (mul_pos (mul_pos h2 h3) h4), ?_⟩
  rw [rms2_sub_vard hm hn a b]
  field_simp

/-- **Overstatement.**  The RMS centring exceeds `σ_eff²` exactly when the larger
group carries the larger variance. -/
theorem rms2_gt_vard {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) {a b : ℝ}
    (hsign : 0 < (m - n) * (a - b)) : vard m n a b < rms2 m n a b := by
  obtain ⟨c, hc, hcd⟩ := rms2_sub_vard_sign hm hn a b
  have hpos : 0 < c * ((m - n) * (a - b)) := mul_pos hc hsign
  linarith

/-- **Understatement.**  The mirror case: larger group, smaller variance. -/
theorem rms2_lt_vard {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) {a b : ℝ}
    (hsign : (m - n) * (a - b) < 0) : rms2 m n a b < vard m n a b := by
  obtain ⟨c, hc, hcd⟩ := rms2_sub_vard_sign hm hn a b
  have hneg : c * ((m - n) * (a - b)) < 0 := mul_neg_of_pos_of_neg hc hsign
  linarith

/-- **The review's `iff`, in both directions.**  `√(E[ŜE²])` equals `σ_eff`
exactly when the variances are equal *or* the groups are balanced — so the
divergence needs a design that is both heteroscedastic and unbalanced. -/
theorem rms2_eq_vard_iff {m n : ℝ} (hm : 2 ≤ m) (hn : 2 ≤ n) (a b : ℝ) :
    rms2 m n a b = vard m n a b ↔ (m = n ∨ a = b) := by
  obtain ⟨c, hc, hcd⟩ := rms2_sub_vard_sign hm hn a b
  have hc0 : c ≠ 0 := ne_of_gt hc
  constructor
  · intro h
    have hx : c * ((m - n) * (a - b)) = 0 := by rw [← hcd, h, sub_self]
    rcases mul_eq_zero.mp hx with h1 | h2
    · exact absurd h1 hc0
    · rcases mul_eq_zero.mp h2 with h3 | h4
      · left; linarith
      · right; linarith
  · intro h
    have hx : (m - n) * (a - b) = 0 := by
      rcases h with h | h
      · rw [h]; ring
      · rw [h]; ring
    have hz : rms2 m n a b - vard m n a b = 0 := by rw [hcd, hx, mul_zero]
    linarith

/-- The two decision thresholds `a = t_d s` and `b = Δ - t_e s` coincide exactly
on `Δ = (t_d + t_e) s` — the review's "the thresholds are equal only when
`Δ = (t_d+t_e)ŜE`". -/
theorem thresholds_eq_iff {td te s Δ : ℝ} :
    td * s = Δ - te * s ↔ Δ = (td + te) * s := by
  have hexp : (td + te) * s = td * s + te * s := by ring
  constructor
  · intro h; linarith
  · intro h; linarith

/-- **The algebraic core of the third `Δ₀` bullet.**  At the fixed margin
`Δ₀ = (t_d+t_e) r`, the thresholds coincide precisely on the event `ŜE = r`,
i.e. only where the realised standard error hits its own RMS centring.

This is the *algebraic* characterisation only.  That the event has probability
zero needs the law of `ŜE` to be atomless, which is outside the formalized
fragment — the same boundary as audit finding C1. -/
theorem coincide_at_delta0_iff {td te r s : ℝ} (h : 0 < td + te) :
    td * s = (td + te) * r - te * s ↔ s = r := by
  rw [thresholds_eq_iff]
  constructor
  · intro hh; exact (mul_left_cancel₀ (ne_of_gt h) hh).symm
  · intro hh; rw [hh]

#print axioms width_eq
#print axioms width_eq_thresholds
#print axioms symm_cancel
#print axioms symm_cancel_split
#print axioms inner_integral_eq_width
#print axioms inner_integral_eq_width_thresholds
#print axioms g_eq_window_width
#print axioms g_branch
#print axioms g_branches_agree_at_kink
#print axioms g_not_convexOn
#print axioms g_lipschitz
#print axioms g_deriv_below_kink
#print axioms g_deriv_mid
#print axioms g_deriv_above
#print axioms foc_quantile
#print axioms foc_lt_half
#print axioms foc_eq_half_iff
#print axioms foc_sign
#print axioms sp2_weights
#print axioms rms2_sub_vard
#print axioms rms2_sub_vard_sign
#print axioms rms2_gt_vard
#print axioms rms2_lt_vard
#print axioms rms2_eq_vard_iff
#print axioms thresholds_eq_iff
#print axioms coincide_at_delta0_iff

end ECR
