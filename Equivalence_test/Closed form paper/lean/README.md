> **Note for the closed-form companion paper (2026-11-04).** This file and `EcrWindow.lean`
> are copied unchanged from the review-stage verification of the ECR simulation paper
> (`_archive/HA/lean/`). References below to `REVIEW_ecr_paper.md`, `REVIEW_21_lean_audit.md`
> and the local build tree are historical; the theorems correspond to Lemma 1, Proposition 1,
> Theorem 1(a) and the first-order-condition algebra of `ecr_closed_form.tex`.

# Lean 4 formalization — REVIEW_ecr_paper §2.1

Machine-checked fragment of the Proposition in `../REVIEW_ecr_paper.md` §2.1.
The findings it supports are written up in `../REVIEW_21_lean_audit.md`.

- **File:** `EcrWindow.lean`
- **Toolchain:** Lean 4.32.2, Mathlib rev `905b95818eb32af7874a58b427f50c1711a5e96c`
- **Status:** compiles clean, exit 0, no warnings. ~115 s when the olean tree is warm in
  the page cache; 390–520 s cold (AV-bound I/O over the ~5 GB tree), so budget ~10 min.
- **Last verified:** 11 August 2026, after §2.1 was restructured into §2.1.1–2.1.7.
  Parts 1–5 re-checked unchanged; Part 6 added in that pass.
- **Build tree:** `C:\Users\asfhah\lean\ecr_formal` (local disk, read-only here — Mathlib's
  olean tree is multi-GB and does not belong on the `Z:` share; `lean file.lean` only
  type-checks and writes nothing back)

## What is actually proved

All 26 theorems depend on exactly `[propext, Classical.choice, Quot.sound]` —
Lean's three standard axioms. No `sorry`, no added axioms.

### Part 1–3 — the identity

| Theorem | Content |
|---|---|
| `width_eq` | `max a b - max (min a b) 0 = \|max b 0 - a\|` for `0 ≤ a` |
| `width_eq_thresholds` | same with `a = t_d s`, `b = Δ - t_e s` (review eq. `#dplus`) |
| `symm_cancel` | `∫ (f x + f (-x)) = h - l` for any `f` with `f z + f (-z) = 1` |
| `symm_cancel_split` | same, split over the two mirror bands (needs integrability) |
| `inner_integral_eq_width` | the two composed: conditional disagreement mass = band width |
| `inner_integral_eq_width_thresholds` | the composition in threshold notation |

### Part 4 — the maximisation integrand `g td te s Δ = |max (Δ - te*s) 0 - td*s|`

| Theorem | Content |
|---|---|
| `g_eq_window_width` | `g` *is* the Part-1 window width — bridges geometry to objective |
| `g_branch` | `g = if te*s ≤ Δ then \|Δ - (td+te)*s\| else td*s` |
| `g_branches_agree_at_kink` | both branches give `T_d` at `Δ = T_e` — no boundary term in `N'` |
| `g_not_convexOn` | **`¬ ConvexOn ℝ Set.univ (g 1 1 1)`** — refutes the review's "`N` is convex" |
| `g_lipschitz` | `g` is 1-Lipschitz in `Δ` uniformly in `s` — licenses `N' = E[∂g/∂Δ]` |
| `g_deriv_below_kink` | slope `0` for `Δ < t_e s` |
| `g_deriv_mid` | slope `-1` for `t_e s < Δ < (t_d+t_e) s` |
| `g_deriv_above` | slope `+1` for `(t_d+t_e) s < Δ` |

### Part 5 — the first-order condition

| Theorem | Content |
|---|---|
| `foc_quantile` | `2 Fw = Fte ⟹ Fw = 1/2 - ε/2`, `ε = 1 - Fte` — `Δ*` is a quantile, not the median |
| `foc_lt_half` | `Fte < 1 ⟹ Fw < 1/2`: strictly below `med(W)` whenever `T_e` is unbounded |
| `foc_eq_half_iff` | `Fw = 1/2 ↔ Fte = 1` — the median characterisation holds *only* at `ε = 0` |
| `foc_sign` | `2Fw - Fte = Fw(2 - Fte/Fw)`: uniqueness needs decreasing elasticity, not convexity |

### Part 6 — `σ_p` versus `σ_eff` (review §2.1.1, eqs. `#esp`–`#delta0`)

Added 11 Aug 2026, after §2.1 was restructured. Sample sizes are carried as **reals**
with `2 ≤ m`, `2 ≤ n`, not as `ℕ` — over `ℕ` the subtraction `m - n` truncates and the
sign rule below would be silently false for `m < n`.

| Theorem | Content |
|---|---|
| `sp2_weights` | `σ_p²` is a weighted mean of the group variances with `df` weights `(m-1)`, `(n-1)`, and the weights sum to `1` |
| `rms2_sub_vard` | **`σ_p²(1/m+1/n) - Var(δ̂) = (m-n)(m+n-1)(a-b) / ((m+n-2)mn)`** — the exact difference |
| `rms2_sub_vard_sign` | the difference is a strictly positive multiple of `(m-n)(a-b)` |
| `rms2_gt_vard` | overstates `σ_eff²` when the larger group carries the larger variance |
| `rms2_lt_vard` | understates it in the mirror case |
| `rms2_eq_vard_iff` | **`= σ_eff²` ⟺ `m = n ∨ a = b`** — both directions |
| `thresholds_eq_iff` | `t_d s = Δ - t_e s ⟺ Δ = (t_d+t_e)s` |
| `coincide_at_delta0_iff` | at `Δ₀ = (t_d+t_e)r` the thresholds coincide ⟺ `ŜE = r` |

`rms2_sub_vard` is the one that mattered most: that identity entered the review during
the August 11 editing pass and was, until this theorem, supported only by exact-rational
sampling over 20,000 random designs. The `iff` in `rms2_eq_vard_iff` is the claim §2.1.1
makes in prose ("**iff** `σ_pre = σ_post` *or* `n_pre = n_post`"), and Lean checks the
direction that prose arguments usually skip.

Four points worth drawing out:

1. **`0 ≤ a` is load-bearing.** It encodes `t_d ≥ 0`, `s ≥ 0`. The width identity
   is false without it, and Lean will not let you omit it.

2. **The inner `max` is not cosmetic.** The file contains a machine-checked
   counterexample: at `t_d = t_e = s = 1`, `Δ = 1/2`, the true width is `1`
   while the naive `|Δ - (t_d + t_e)s|` gives `3/2` — and Lean checks the
   `≠` itself. This is the formal counterpart of the review's observation that
   dropping the inner `max` costs up to `2.5×10⁻²`, and it is the form
   `check_10`'s `iecr_closed` actually implements.

3. **The Gaussian never appears.** `symm_cancel` is stated for an arbitrary `f`
   satisfying `f z + f (-z) = 1`. The normal law enters only at instantiation.
   This is *stronger* than the review's own summary of it — see finding C2 in the
   audit: `σ_eff` does not cancel from iECR, only the sampling law of `δ̂` does.

4. **One review claim is refuted outright, one is qualified.** `g_not_convexOn`
   refutes "`N` is convex" — that one is entirely inside Lean. `foc_eq_half_iff`
   shows the median characterisation holds *only* when `P(T_e ≤ Δ*) = 1`; that the
   review's model never satisfies it is a **support argument made in prose**, not in
   Lean (Mathlib has no χ²). Lean checks the consequence, not the premise. Both
   repairs are in `../REVIEW_21_lean_audit.md` (C1, C3).

## What is NOT proved, and why

The distributional half of the Proposition is **not** formalized. Mathlib as of
this revision has no chi-squared distribution, no Student-t, and no proof that
the sample mean and sample variance of a normal sample are independent
(Cochran). Building those is a large project in its own right, not something to
attempt inside a peer review.

So the following remain assumptions, stated in the file's docstrings rather than
hidden as axioms:

- `δ̂ ⟂ ŜE` and `δ̂ ~ N(δ, σ_eff²)`
- `ŜE = σ_eff √(V/df)` with `V ~ χ²_df` (the review's Lemma)
- the outer averaging over `ŜE`, and the finite-range truncation remainder
- the elasticity condition that makes the stationary point of `N` unique
  (verified numerically for `df ∈ [6,100]`, not proved — audit C3)
- `med(√(V/df)) = √(med(V)/df)` (monotone transformation — standard)
- **Part 6:** `E[S_p²] = σ_p²`. Part 6 defines `rms2` as the *algebraic* expression
  `σ_p²(1/m+1/n)` and proves everything downstream of it; that this expression is
  `E[ŜE²]` is linearity of expectation, stated in the file's docstring rather than
  formalized. Nothing in Part 6 is phrased as an expectation.
- **Part 6:** the step from squares to roots. The theorems compare `rms2` with `vard`,
  i.e. `E[ŜE²]` with `σ_eff²`; §2.1.1's prose compares `√(E[ŜE²])` with `σ_eff`. For
  non-negative variances these are equivalent by monotonicity of `√`, which is not
  formalized here (and note Part 6 deliberately assumes nothing about the sign of
  `a`, `b` — the squared statements hold for arbitrary reals).
- **Part 6:** that threshold coincidence has *probability zero*.
  `coincide_at_delta0_iff` gives the algebraic characterisation — coincidence ⟺
  `ŜE = r` — but "probability zero" needs the law of `ŜE` to be atomless, the same
  boundary as audit finding C1.

**Read the artifact accordingly:** it verifies the *deterministic algebra, the
measure-theoretic cancellation, and the branch/slope structure of the
maximisation* in §2.1. It does not verify the distributional Lemma, and it shows
that the `Δ* = med(W)` characterisation is an approximation rather than an
identity.

## Reproducing

```powershell
$pk = "C:\Users\asfhah\lean\ecr_formal\.lake\packages"
$dirs = Get-ChildItem $pk -Directory |
          ForEach-Object { Join-Path $_.FullName ".lake\build\lib\lean" } |
          Where-Object { Test-Path $_ }
$env:LEAN_PATH = ($dirs -join ';')
# Pin the toolchain explicitly.  Do NOT rely on PATH: elan resolves a bare `lean`
# outside a package directory to the *default* toolchain, which on this machine is
# now 4.33.0 — it silently downloads it and then dies with
#   "failed to read file ...Basic.olean, incompatible header"
# because the Mathlib oleans were built with 4.32.2.
$lean = "$env:USERPROFILE\.elan\toolchains\leanprover--lean4---v4.32.2\bin\lean.exe"
& $lean EcrWindow.lean
```

Exit 0 with 26 `depends on axioms: [propext, Classical.choice, Quot.sound]` lines and
nothing else is the pass condition.

`lake env lean` also works but is much slower here; and a full `import Mathlib`
(rather than the four narrow imports used) did not complete in reasonable time
on this machine — apparently AV-bound I/O over the ~5 GB olean tree.
