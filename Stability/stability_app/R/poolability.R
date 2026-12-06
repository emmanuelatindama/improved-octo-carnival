# -----------------------------------------------------------------------------
# Stability App - poolability assessment via linear mixed-effects model
#
# Engine: lmerTest::lmer (REML) with Type III tests and Kenward-Roger
# denominator degrees of freedom, to match JMP Fit Model (Standard Least
# Squares, REML). Nominal factors use sum-to-zero (effect) coding like JMP.
#
# Random-structure waterfall (per non-poolable group):
#
#   1. Full mixed model:
#        (1 | Batch[...]) + (0 + Time | Batch[...])
#
#   2. If full model is singular, inspect which component is degenerate, then
#      for that component compare — via ML AIC — keeping it vs replacing it
#      with an equivalent fixed effect before dropping it entirely:
#
#        Slope singular only:
#          (a) intercept-only random                   [no slope]
#          (b) intercept-only random + batch*Time fixed [slope as fixed]
#          -> use whichever has lower AIC; report why
#
#        Intercept singular only:
#          (a) slope-only random                       [no intercept]
#          (b) batch fixed + slope-only random          [intercept as fixed]
#          -> use whichever has lower AIC; report why
#
#        Both singular or model error -> step 3
#        If the simplified/hybrid model is still singular -> step 3
#
#   3. Fixed-effects-only fallback (lm).  Three candidate models compared by
#      AIC — the model_status reports which was best and why:
#        (a) factorial + Batch[...] + Time:Batch[...]  (intercept + slope fixed)
#        (b) factorial + Batch[...]                    (intercept only fixed)
#        (c) factorial                                 (batch not significant)
#
# Fixed-effect reduction (AIC via ML for LMM, direct AIC for lm):
#   After settling the batch structure, higher-order factor interactions
#   (Time:f1:f2, f1:f2) are removed one at a time if AIC does not worsen.
#   Time, all factor main effects, and all Time:factor two-ways are always
#   retained (the poolability terms of interest).
#
# The model_status column in $summary explains every decision taken.
# -----------------------------------------------------------------------------

# Validate selections before running. Returns a character vector of errors.
validate_poolability_inputs <- function(response_col, time_col, batch_col,
                                        poolable, nonpoolable, available_cols) {
  errs <- character(0)

  if (is.null(response_col) || !nzchar(response_col)) {
    errs <- c(errs, "Select a response variable.")
  } else if (!(response_col %in% available_cols)) {
    errs <- c(errs, "Selected response variable is not present in the data.")
  }

  if (is.null(time_col))  errs <- c(errs, "No time column detected (name should contain 'time').")
  if (is.null(batch_col)) errs <- c(errs, "No batch column detected (name should contain 'batch').")
  if (length(poolable) == 0) errs <- c(errs, "Select at least one poolability factor.")

  overlap <- intersect(poolable, nonpoolable)
  if (length(overlap) > 0) {
    errs <- c(errs, paste0(
      "A factor cannot be both poolable and non-poolable: ",
      paste(overlap, collapse = ", "), "."
    ))
  }

  errs
}

# Build the label that identifies each non-poolable group.
.group_labels <- function(df, nonpoolable) {
  cols <- nonpoolable[nonpoolable %in% names(df)]
  if (length(cols) == 0) return(rep("ALL", nrow(df)))
  apply(df[, cols, drop = FALSE], 1, function(r) paste(r, collapse = " | "))
}

# Row-bind frames that may have different columns.
.bind_rows_fill <- function(rows) {
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(data.frame())
  all_cols <- unique(unlist(lapply(rows, names), use.names = FALSE))
  normalized <- lapply(rows, function(x) {
    miss <- setdiff(all_cols, names(x))
    for (m in miss) x[[m]] <- NA
    x[, all_cols, drop = FALSE]
  })
  do.call(rbind, normalized)
}

# Relabel an ANOVA term (safe names) back to original column names.
.relabel_term <- function(term, rev_map) {
  pieces <- strsplit(term, ":", fixed = TRUE)[[1]]
  pieces <- vapply(pieces, function(p) {
    if (!is.null(rev_map[[p]])) rev_map[[p]] else p
  }, character(1))
  paste(pieces, collapse = ":")
}

# ---- Model-fitting helpers --------------------------------------------------

# Fit lmer with REML, suppressing singularity warnings.
.lmer_reml <- function(formula_str, data) {
  tryCatch(
    lmerTest::lmer(
      stats::as.formula(formula_str),
      data    = data,
      REML    = TRUE,
      control = lme4::lmerControl(
        check.conv.singular = "ignore",
        check.nobs.vs.nRE   = "ignore"
      )
    ),
    error = function(e) e
  )
}

# Fit lmer with ML — used only for AIC comparison of candidate models.
.lmer_ml <- function(formula_str, data) {
  tryCatch(
    lme4::lmer(
      stats::as.formula(formula_str),
      data    = data,
      REML    = FALSE,
      control = lme4::lmerControl(
        check.conv.singular = "ignore",
        check.nobs.vs.nRE   = "ignore"
      )
    ),
    error = function(e) NULL
  )
}

# Is the overall model singular?
.is_singular <- function(fit) {
  if (inherits(fit, "error")) return(TRUE)
  tryCatch(lme4::isSingular(fit, tol = 1e-4), error = function(e) TRUE)
}

# Is the random slope variance near zero?
.slope_var_zero <- function(fit, safe_time_name) {
  if (!inherits(fit, "merMod")) return(FALSE)
  vc <- tryCatch(as.data.frame(lme4::VarCorr(fit)), error = function(e) NULL)
  if (is.null(vc) || nrow(vc) == 0) return(TRUE)
  rows <- vc[!is.na(vc$var1) & vc$var1 == safe_time_name & is.na(vc$var2), , drop = FALSE]
  if (nrow(rows) == 0) return(FALSE)
  any(rows$vcov < 1e-8)
}

# Is the random intercept variance near zero?
.intercept_var_zero <- function(fit) {
  if (!inherits(fit, "merMod")) return(FALSE)
  vc <- tryCatch(as.data.frame(lme4::VarCorr(fit)), error = function(e) NULL)
  if (is.null(vc) || nrow(vc) == 0) return(TRUE)
  rows <- vc[!is.na(vc$var1) & vc$var1 == "(Intercept)" & is.na(vc$var2), , drop = FALSE]
  if (nrow(rows) == 0) return(FALSE)
  any(rows$vcov < 1e-8)
}

# ML AIC for a formula string; Inf on failure.
.aic_ml <- function(formula_str, data) {
  fit <- .lmer_ml(formula_str, data)
  if (is.null(fit)) Inf else AIC(fit)
}

# ---- Fixed-effect helpers ---------------------------------------------------

# Find the term label that is an interaction of exactly these variables.
.find_interaction_label <- function(term_labels, vars) {
  vars_sorted <- sort(vars)
  for (t in term_labels) {
    pieces <- sort(strsplit(t, ":", fixed = TRUE)[[1]])
    if (length(pieces) == length(vars_sorted) && identical(pieces, vars_sorted)) return(t)
  }
  NULL
}

# Get fixed-effect term labels from an lm or lmer object.
.get_fixed_labels <- function(fit) {
  if (inherits(fit, "lm")) {
    attr(terms(fit), "term.labels")
  } else {
    attr(terms(stats::formula(fit, fixed.only = TRUE)), "term.labels")
  }
}

# AIC for fixed-effect comparison: ML for LMM, direct AIC for lm.
.compare_aic <- function(term_labels, safe_resp, rand_struct, rand_txt, data) {
  if (length(term_labels) == 0) return(Inf)
  fixed_str <- paste0(safe_resp, " ~ ", paste(term_labels, collapse = " + "))
  if (rand_struct == "none") {
    fit <- tryCatch(stats::lm(stats::as.formula(fixed_str), data = data),
                   error = function(e) NULL)
    return(if (is.null(fit)) Inf else AIC(fit))
  }
  ml_fit <- .lmer_ml(paste0(fixed_str, " + ", rand_txt), data)
  if (is.null(ml_fit)) Inf else AIC(ml_fit)
}

# Type III F-test for one term in an lm via explicit model comparison.
# Drops the term regardless of hierarchy — valid for Type III with effect coding.
.type3_lm <- function(full_fit, term_label, safe_resp, data) {
  all_labels <- attr(terms(full_fit), "term.labels")
  if (!(term_label %in% all_labels)) {
    return(list(numDF = NA_integer_, denDF = NA_integer_, F = NA_real_, p = NA_real_))
  }
  reduced_labels <- setdiff(all_labels, term_label)
  reduced_str <- if (length(reduced_labels) == 0) {
    paste(safe_resp, "~ 1")
  } else {
    paste(safe_resp, "~", paste(reduced_labels, collapse = " + "))
  }
  red <- tryCatch(stats::lm(stats::as.formula(reduced_str), data = data),
                 error = function(e) NULL)
  if (is.null(red)) {
    return(list(numDF = NA_integer_, denDF = NA_integer_, F = NA_real_, p = NA_real_))
  }
  f_tab <- tryCatch(stats::anova(red, full_fit), error = function(e) NULL)
  if (is.null(f_tab) || nrow(f_tab) < 2) {
    return(list(numDF = NA_integer_, denDF = NA_integer_, F = NA_real_, p = NA_real_))
  }
  list(
    numDF = as.integer(abs(f_tab[2, "Df"])),
    denDF = as.integer(full_fit$df.residual),
    F     = as.numeric(f_tab[2, "F"]),
    p     = as.numeric(f_tab[2, "Pr(>F)"])
  )
}

# ---- Main per-group fitter --------------------------------------------------

.fit_one_group <- function(sub_df, grp_name, response_col, time_col, batch_col,
                           poolable, alpha,
                           batch_unit_mode = c("nested", "batch_only")) {
  batch_unit_mode <- match.arg(batch_unit_mode)

  # ---- Map modelled columns to safe internal names --------------------------
  safe_resp  <- ".resp"
  safe_time  <- ".tt"
  safe_batch <- ".batch"
  safe_pf    <- paste0(".f", seq_along(poolable))
  names(safe_pf) <- poolable

  work <- data.frame(
    .resp  = make_response_numeric(sub_df[[response_col]]),
    .tt    = suppressWarnings(as.numeric(as.character(sub_df[[time_col]]))),
    .batch = droplevels(as.factor(sub_df[[batch_col]])),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  for (pf in poolable) {
    work[[safe_pf[[pf]]]] <- droplevels(as.factor(sub_df[[pf]]))
  }
  # Batch unit used for the eligibility rules only (never modelled directly):
  # the batch column, crossed with the poolable factors in "nested" mode.
  work$.bu <- batch_unit_keys(sub_df, batch_col, poolable, batch_unit_mode)

  work <- work[stats::complete.cases(work), , drop = FALSE]

  summary_stub <- function(status) {
    data.frame(group = grp_name, n = nrow(work), model_status = status,
               stringsAsFactors = FALSE, check.names = FALSE)
  }

  # ---- Eligibility rules (shared with the stability engine) ----------------
  # 1. drop batch units with too few usable points; 2. analyse this
  # factor-level combination only if enough batch units survive. Applying the
  # same two rules here keeps Phase 2 and Phase 3 on identical batches, so a
  # poolability decision can never be based on data the stability fit excludes.
  dropped_units <- character(0)
  if (nrow(work) > 0) {
    res <- drop_small_batch_units(work, unit_col = ".bu")
    work <- res$work
    dropped_units <- res$dropped
  }
  n_units <- length(unique(as.character(work$.bu)))
  if (n_units < STAB_MIN_BATCH_UNITS) {
    return(list(
      summary = summary_stub(paste0(
        "Not analysed: ", n_units, " batch unit(s) after dropping batches with <",
        STAB_MIN_BATCH_TIMEPOINTS, " timepoints; ", STAB_MIN_BATCH_UNITS, " required.")),
      anova = NULL
    ))
  }

  if (nrow(work) < 3) {
    return(list(summary = summary_stub("Too few complete rows to fit a model."),
                anova = NULL))
  }

  # ---- Determine testable vs single-level factors ---------------------------
  testable     <- character(0)
  single_level <- character(0)
  for (pf in poolable) {
    sf <- safe_pf[[pf]]
    work[[sf]] <- droplevels(work[[sf]])
    if (nlevels(work[[sf]]) >= 2) testable <- c(testable, pf)
    else                           single_level <- c(single_level, pf)
  }
  safe_testable <- safe_pf[testable]   # named: original_name -> safe_name

  # ---- Random grouping variable (Batch nested in poolability cell) ----------
  pool_cols <- c(unname(safe_testable), safe_batch)
  work$.pool_group <- droplevels(interaction(work[, pool_cols, drop = FALSE], drop = TRUE))
  if (nlevels(work$.pool_group) < 2) {
    return(list(
      summary = summary_stub("Only one batch/cell present; random structure not estimable."),
      anova = NULL
    ))
  }

  # ---- Reverse-label map (safe names -> readable names) ---------------------
  pool_group_label <- if (length(testable) == 0) batch_col else
    paste0(batch_col, "[", paste(testable, collapse = ", "), "]")

  rev_map <- as.list(c(
    stats::setNames(response_col,     safe_resp),
    stats::setNames(time_col,         safe_time),
    stats::setNames(batch_col,        safe_batch),
    stats::setNames(poolable,         safe_pf),
    stats::setNames(pool_group_label, ".pool_group")
  ))

  # ---- Effect (sum-to-zero) coding — applies to all fits below --------------
  old_contr <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old_contr), add = TRUE)

  # ---- Build fixed-effects formula (full factorial of Time * factors) -------
  rhs_terms   <- c(safe_time, unname(safe_testable))
  fixed_str   <- paste0(safe_resp, " ~ ", paste(rhs_terms, collapse = " * "))
  base_labels <- attr(stats::terms(stats::as.formula(fixed_str)), "term.labels")

  # Random-effect formula strings
  rand_full       <- paste0("(1 | .pool_group) + (0 + ", safe_time, " | .pool_group)")
  rand_int_only   <- "(1 | .pool_group)"
  rand_slope_only <- paste0("(0 + ", safe_time, " | .pool_group)")

  # Fixed-effect equivalents for the batch components
  fix_batch_int   <- ".pool_group"
  fix_batch_slope <- paste0(safe_time, ":.pool_group")

  # Human-readable names for reporting
  hr_int   <- pool_group_label                           # e.g. "Batch[Strength]"
  hr_slope <- paste0(time_col, ":", pool_group_label)   # e.g. "Time:Batch[Strength]"

  # ---- Step 1: Random-structure waterfall -----------------------------------
  rand_struct <- "full"
  rand_notes  <- character(0)

  fit <- .lmer_reml(paste0(fixed_str, " + ", rand_full), work)

  if (!inherits(fit, "error") && !.is_singular(fit)) {
    rand_notes <- "random intercept + slope (full mixed model)"

  } else {
    model_errored  <- inherits(fit, "error")
    slope_zero     <- if (model_errored) NA else .slope_var_zero(fit, safe_time)
    intercept_zero <- if (model_errored) NA else .intercept_var_zero(fit)

    # ---- 1B: slope is the only degenerate component -------------------------
    if (isTRUE(slope_zero) && !isTRUE(intercept_zero)) {
      str_no_slope     <- paste0(fixed_str, " + ", rand_int_only)
      str_slope_as_fix <- paste0(fixed_str, " + ", fix_batch_slope, " + ", rand_int_only)

      aic_no_slope     <- .aic_ml(str_no_slope, work)
      aic_slope_as_fix <- .aic_ml(str_slope_as_fix, work)

      if (aic_slope_as_fix <= aic_no_slope) {
        fit         <- .lmer_reml(str_slope_as_fix, work)
        rand_struct <- "int_only"
        rand_notes  <- paste0(
          "random slope singular: replaced with fixed effect (", hr_slope, ") — ",
          "lower AIC (", round(aic_slope_as_fix, 1), " vs ", round(aic_no_slope, 1), "); ",
          "random intercept retained"
        )
      } else {
        fit         <- .lmer_reml(str_no_slope, work)
        rand_struct <- "int_only"
        rand_notes  <- paste0(
          "random slope singular: dropped — ",
          "AIC favoured removal over fixed-effect replacement (",
          round(aic_no_slope, 1), " vs ", round(aic_slope_as_fix, 1), "); ",
          "random intercept retained"
        )
      }

      if (.is_singular(fit)) {
        rand_notes  <- paste0(rand_notes, "; random intercept also singular — using fixed effects")
        rand_struct <- "none"
      }

    # ---- 1C: intercept is the only degenerate component --------------------
    } else if (!isTRUE(slope_zero) && isTRUE(intercept_zero)) {
      str_no_int     <- paste0(fixed_str, " + ", rand_slope_only)
      str_int_as_fix <- paste0(fixed_str, " + ", fix_batch_int, " + ", rand_slope_only)

      aic_no_int     <- .aic_ml(str_no_int, work)
      aic_int_as_fix <- .aic_ml(str_int_as_fix, work)

      if (aic_int_as_fix <= aic_no_int) {
        fit         <- .lmer_reml(str_int_as_fix, work)
        rand_struct <- "slope_only"
        rand_notes  <- paste0(
          "random intercept singular: replaced with fixed effect (", hr_int, ") — ",
          "lower AIC (", round(aic_int_as_fix, 1), " vs ", round(aic_no_int, 1), "); ",
          "random slope retained"
        )
      } else {
        fit         <- .lmer_reml(str_no_int, work)
        rand_struct <- "slope_only"
        rand_notes  <- paste0(
          "random intercept singular: dropped — ",
          "AIC favoured removal over fixed-effect replacement (",
          round(aic_no_int, 1), " vs ", round(aic_int_as_fix, 1), "); ",
          "random slope retained"
        )
      }

      if (.is_singular(fit)) {
        rand_notes  <- paste0(rand_notes, "; random slope also singular — using fixed effects")
        rand_struct <- "none"
      }

    # ---- 1D: both degenerate or model error → fall through to lm -----------
    } else {
      rand_notes  <- if (model_errored)
        "mixed model failed to converge — using fixed effects"
      else
        "random intercept and slope both singular — using fixed effects"
      rand_struct <- "none"
    }
  }

  # ---- Step 2: Fixed-effects fallback — batch as fixed effect (lm) ----------
  # Three practically meaningful candidates compared by AIC; the best is used
  # and the reason is recorded in the model status.
  batch_notes <- character(0)

  if (rand_struct == "none") {
    .try_lm <- function(labels) {
      str <- paste0(safe_resp, " ~ ", paste(labels, collapse = " + "))
      tryCatch(stats::lm(stats::as.formula(str), data = work), error = function(e) NULL)
    }

    candidates <- list(
      list(lbl  = c(base_labels, fix_batch_int, fix_batch_slope),
           note = paste0("fixed effects only: ", hr_int, " + ", hr_slope,
                         " added (best AIC)")),
      list(lbl  = c(base_labels, fix_batch_int),
           note = paste0("fixed effects only: ", hr_int,
                         " added — slope not significant (best AIC)")),
      list(lbl  = base_labels,
           note = "fixed effects only: batch not significant — dropped (best AIC)")
    )

    fits_lm <- lapply(candidates, function(cand) .try_lm(cand$lbl))
    aics    <- vapply(fits_lm, function(f) if (is.null(f)) Inf else AIC(f), numeric(1))
    best    <- which.min(aics)

    if (!is.null(fits_lm[[best]])) {
      fit         <- fits_lm[[best]]
      batch_notes <- candidates[[best]]$note
    } else {
      fit <- tryCatch(stats::lm(stats::as.formula(fixed_str), data = work), error = function(e) e)
      batch_notes <- "fixed-effect batch assessment failed — factorial model only"
    }
  }

  if (inherits(fit, "error")) {
    return(list(summary = summary_stub(paste0("Model failed: ", conditionMessage(fit))),
                anova = NULL))
  }

  # ---- Step 3: Factor-interaction reduction via AIC -------------------------
  # Higher-order interactions among poolability factors are tested for removal
  # (most complex first). Batch fixed terms, Time, factor mains, and all
  # Time:factor two-ways are always protected.
  fix_notes <- character(0)

  if (length(safe_testable) >= 2) {
    rand_txt_aic <- switch(rand_struct,
      "full"       = rand_full,
      "int_only"   = rand_int_only,
      "slope_only" = rand_slope_only,
      ""
    )

    current_labels <- .get_fixed_labels(fit)
    current_aic    <- .compare_aic(current_labels, safe_resp, rand_struct, rand_txt_aic, work)
    dropped        <- character(0)

    # Candidate A: Time:f1:f2 three-way
    three_way <- .find_interaction_label(current_labels, c(safe_time, unname(safe_testable)))
    if (!is.null(three_way)) {
      new_labels <- setdiff(current_labels, three_way)
      new_aic    <- .compare_aic(new_labels, safe_resp, rand_struct, rand_txt_aic, work)
      if (is.finite(new_aic) && new_aic <= current_aic) {
        current_labels <- new_labels; current_aic <- new_aic
        dropped <- c(dropped, .relabel_term(three_way, rev_map))
      }
    }

    # Candidate B: f1:f2 factor-by-factor (no Time)
    ff_term <- .find_interaction_label(current_labels, unname(safe_testable))
    if (!is.null(ff_term)) {
      new_labels <- setdiff(current_labels, ff_term)
      new_aic    <- .compare_aic(new_labels, safe_resp, rand_struct, rand_txt_aic, work)
      if (is.finite(new_aic) && new_aic <= current_aic) {
        current_labels <- new_labels
        dropped <- c(dropped, .relabel_term(ff_term, rev_map))
      }
    }

    if (length(dropped) > 0) {
      new_fixed_str <- paste0(safe_resp, " ~ ", paste(current_labels, collapse = " + "))
      if (rand_struct == "none") {
        new_fit <- tryCatch(stats::lm(stats::as.formula(new_fixed_str), data = work),
                            error = function(e) NULL)
      } else {
        new_rand <- switch(rand_struct,
          "full"       = rand_full,
          "int_only"   = rand_int_only,
          "slope_only" = rand_slope_only
        )
        new_fit <- .lmer_reml(paste0(new_fixed_str, " + ", new_rand), work)
        if (inherits(new_fit, "error")) new_fit <- NULL
      }
      if (!is.null(new_fit)) fit <- new_fit
      fix_notes <- paste0("higher-order factor interactions reduced (dropped: ",
                          paste(dropped, collapse = ", "), " — lower AIC)")
    }
  }

  # ---- Step 4: ANOVA table and p-values ------------------------------------
  if (rand_struct != "none") {
    # LMM: Type III tests with Kenward-Roger denominator DF
    an <- tryCatch(stats::anova(fit, type = 3, ddf = "Kenward-Roger"), error = function(e) NULL)
    if (is.null(an) || !("Pr(>F)" %in% colnames(an))) {
      return(list(summary = summary_stub("Model fit but interaction tests unavailable."),
                  anova = NULL))
    }
    safe_terms <- rownames(an)
    pvals      <- stats::setNames(an[, "Pr(>F)"], safe_terms)

    anova_df <- data.frame(
      group     = grp_name,
      term      = vapply(safe_terms, .relabel_term, character(1), rev_map = rev_map),
      numDF     = if ("NumDF"   %in% colnames(an)) an[, "NumDF"]           else NA,
      denDF     = if ("DenDF"   %in% colnames(an)) round(an[, "DenDF"], 2) else NA,
      `F-value` = if ("F value" %in% colnames(an)) an[, "F value"]         else NA,
      `p-value` = pvals,
      row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE
    )
  } else {
    # lm: Type III F-tests via explicit drop-one model comparisons
    safe_terms <- attr(terms(fit), "term.labels")
    type3      <- lapply(safe_terms, function(t) .type3_lm(fit, t, safe_resp, work))
    pvals      <- stats::setNames(vapply(type3, function(r) r$p, numeric(1)), safe_terms)

    anova_df <- data.frame(
      group     = grp_name,
      term      = vapply(safe_terms, .relabel_term, character(1), rev_map = rev_map),
      numDF     = vapply(type3, function(r) r$numDF, integer(1)),
      denDF     = vapply(type3, function(r) r$denDF, integer(1)),
      `F-value` = vapply(type3, function(r) r$F,     numeric(1)),
      `p-value` = pvals,
      row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE
    )
  }

  # ---- Step 5: Build poolability decision summary ---------------------------
  dropped_note <- if (length(single_level) == 0) "" else
    paste0("Dropped (single-level): ", paste(single_level, collapse = ", "))

  all_notes <- c(
    rand_notes,
    batch_notes,
    fix_notes,
    if (length(dropped_units) > 0)
      paste0("dropped batch(es) with <", STAB_MIN_BATCH_TIMEPOINTS, " timepoints: ",
             paste(dropped_units, collapse = ", "))
    else character(0),
    if (length(single_level) > 0)
      paste0("factor not testable (single level): ", paste(single_level, collapse = ", "))
    else character(0)
  )
  status <- if (length(all_notes) == 0) "OK" else
    paste0("OK — ", paste(all_notes, collapse = "; "))

  row_out <- summary_stub(status)

  not_poolable <- character(0)
  for (pf in poolable) {
    sf <- safe_pf[[pf]]
    if (pf %in% single_level) {
      row_out[[paste0("p(Time x ", pf, ")")]] <- NA_real_
      next
    }
    p_val <- NA_real_
    for (t in safe_terms) {
      pieces <- strsplit(t, ":", fixed = TRUE)[[1]]
      if (length(pieces) == 2 && all(c(safe_time, sf) %in% pieces)) {
        p_val <- as.numeric(pvals[[t]]); break
      }
    }
    row_out[[paste0("p(Time x ", pf, ")")]] <- p_val
    if (!is.na(p_val) && p_val <= alpha) not_poolable <- c(not_poolable, pf)
  }

  # Higher-order Time interaction — only if still in model after factor reduction.
  if (length(safe_testable) >= 2) {
    p_high <- NA_real_
    for (t in safe_terms) {
      pieces <- strsplit(t, ":", fixed = TRUE)[[1]]
      if (length(pieces) == (length(safe_testable) + 1) &&
          safe_time %in% pieces && all(unname(safe_testable) %in% pieces)) {
        p_high <- as.numeric(pvals[[t]]); break
      }
    }
    row_out[["p(Time x all factors)"]] <- p_high
    if (!is.na(p_high) && p_high <= alpha) {
      not_poolable <- c(not_poolable, paste(testable, collapse = " x "))
    }
  } else {
    row_out[["p(Time x all factors)"]] <- NA_real_
  }

  row_out[["poolable"]]           <- length(not_poolable) == 0
  row_out[["not_poolable_terms"]] <- if (length(not_poolable) == 0) "" else
                                       paste(not_poolable, collapse = ", ")
  row_out[["dropped_factors"]]    <- dropped_note

  list(summary = row_out, anova = anova_df)
}

# Main entry point: run poolability assessment by non-poolable group.
# Returns list(summary = <df>, anova = <df>).
run_poolability_analysis <- function(df, response_col, time_col, batch_col,
                                     poolable, nonpoolable, alpha = 0.05,
                                     batch_unit_mode = c("nested", "batch_only")) {
  batch_unit_mode <- match.arg(batch_unit_mode)
  errs <- validate_poolability_inputs(
    response_col, time_col, batch_col, poolable, nonpoolable, names(df)
  )
  if (length(errs) > 0) stop(paste(errs, collapse = " "))

  labels <- .group_labels(df, nonpoolable)
  groups <- split(seq_len(nrow(df)), labels)
  # Number-aware group order (e.g. 5 mg before 10 mg) instead of text order.
  group_names <- names(groups)[natural_order_split(names(groups))]

  fits <- lapply(group_names, function(g) {
    sub_df <- df[groups[[g]], , drop = FALSE]
    .fit_one_group(
      sub_df = sub_df, grp_name = g,
      response_col = response_col, time_col = time_col, batch_col = batch_col,
      poolable = poolable, alpha = alpha, batch_unit_mode = batch_unit_mode
    )
  })

  summary_df <- .bind_rows_fill(lapply(fits, `[[`, "summary"))
  anova_df   <- .bind_rows_fill(lapply(fits, `[[`, "anova"))

  if (nrow(summary_df) == 0) {
    summary_df <- data.frame(message = "No poolability results generated.",
                             stringsAsFactors = FALSE, check.names = FALSE)
  }
  if (nrow(anova_df) == 0) {
    anova_df <- data.frame(message = "No ANOVA tables generated.",
                           stringsAsFactors = FALSE, check.names = FALSE)
  }

  list(summary = summary_df, anova = anova_df)
}
