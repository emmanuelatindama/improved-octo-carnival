# -----------------------------------------------------------------------------
# Stability App - JMP-style stability analysis (Phase 3)
#
# Uses the poolability results (Phase 2) and the selected non-poolability
# factors to build analysis groups, then fits the appropriate fixed-effects
# stability model per group using BATCH-COUNT-BASED significance levels.
#
# Analysis-group construction:
#   * Always split by the non-poolability factor level combinations.
#   * Within each such base group, additionally split by any POOLABILITY factor
#     that was found NOT poolable in that group (Phase 2, alpha = 0.05).
#     Factors found poolable are pooled (not split).
#
# Per analysis group:
#   1. n_batches -> alpha via get_phase3_alpha()
#   2. additive    : response ~ batch + time
#   3. interaction : response ~ batch + time + batch:time
#   4. F-test      : anova(additive, interaction) -> p_interaction
#
#   Branch A (slopes poolable?  p_interaction > alpha):
#     YES -> test intercepts (Branch B)
#     NO  -> slopes NOT poolable; use interaction model; select worst batch.
#
#   Branch B (intercepts poolable?  p_batch > alpha):
#     common <- response ~ time;  p_batch = anova(common, additive)
#     YES -> common slope, common intercept   (response ~ time)
#     NO  -> common slope, separate intercept (response ~ batch + time)
#
# Worst-batch (only when slopes NOT poolable): order statistic by batch count,
# ranking batches by the 95% confidence limit of their slope and the spec side.
#
# NOTE on special characters: response/time/batch may contain spaces or % etc.
# We map them to safe internal names (.resp, .tt, .batch) before fitting.
# -----------------------------------------------------------------------------

# Batch-count-based significance level (Phase 3).
get_phase3_alpha <- function(n_batches) {
  if (n_batches < 5)  return(0.25)
  if (n_batches < 10) return(0.20)
  if (n_batches < 20) return(0.13)
  0.066
}

# Order statistic (kth worst batch) by batch count.
get_worst_batch_order <- function(n_batches) {
  if (n_batches < 8)  return(1L)
  if (n_batches < 13) return(2L)
  if (n_batches < 23) return(3L)
  4L
}

# Which poolability factors should split a given base group? A factor splits the
# group when its Time-interaction p-value in the Phase-2 summary is <= pool_alpha
# (i.e. slopes differ across that factor -> not poolable -> analyse separately).
determine_split_factors <- function(summary_df, group_label, poolable, pool_alpha = 0.05) {
  if (is.null(summary_df) || !("group" %in% names(summary_df))) return(character(0))
  row <- summary_df[summary_df$group == group_label, , drop = FALSE]
  if (nrow(row) == 0) return(character(0))

  split <- character(0)
  for (pf in poolable) {
    col <- paste0("p(Time x ", pf, ")")
    if (col %in% names(row)) {
      pv <- suppressWarnings(as.numeric(row[[col]][1]))
      if (!is.na(pv) && pv <= pool_alpha) split <- c(split, pf)
    }
  }
  split
}

# Slope confidence-limit margin of error, matching JMP / ICH Q1E convention:
#   * two-sided spec -> 95% two-sided   bound: qt(0.975, df) * SE
#   * one-sided spec -> 95% one-sided   bound: qt(0.95,  df) * SE
# (R's confint() always uses qt(0.975), so one-sided specs need this explicit
#  margin to match JMP.)
.slope_margin <- function(df, se, spec_type) {
  p <- if (identical(spec_type, "two.sided")) 0.975 else 0.95
  stats::qt(p, df = df) * se
}

# Intercept (fitted value at time 0) that pairs with the reported slope. For a
# simple response ~ time model this is the model intercept; for a common-slope /
# separate-intercept model (response ~ batch + time) it is the mean fitted value
# at time 0 across batches (the average line level).
.fit_intercept <- function(fit) {
  xl <- fit$xlevels[[".batch"]]
  nd <- if (is.null(xl)) data.frame(.tt = 0)
        else data.frame(.tt = 0, .batch = factor(xl, levels = xl))
  val <- tryCatch(mean(as.numeric(stats::predict(fit, newdata = nd))),
                  error = function(e) NA_real_)
  val
}

# Extract slope estimate/SE/p/CI/RMSE/intercept for a single term from an lm fit,
# using the spec-sidedness-aware confidence-limit margin.
.slope_stats <- function(fit, term, spec_type) {
  co <- summary(fit)$coefficients
  dfres <- stats::df.residual(fit)
  intercept <- .fit_intercept(fit)
  if (!(term %in% rownames(co))) {
    return(list(est = NA_real_, se = NA_real_, p = NA_real_,
                lo = NA_real_, hi = NA_real_, rmse = NA_real_, df = dfres,
                intercept = intercept))
  }
  est <- unname(co[term, "Estimate"])
  se  <- unname(co[term, "Std. Error"])
  moe <- .slope_margin(dfres, se, spec_type)
  list(
    est = est,
    se  = se,
    p   = unname(co[term, "Pr(>|t|)"]),
    lo  = est - moe,
    hi  = est + moe,
    rmse = summary(fit)$sigma,
    df  = dfres,
    intercept = intercept
  )
}

# Worst-batch selection from the separate-slope model (cell-means form gives the
# same per-batch slope/SE/p and the same residual sigma as the interaction
# model value ~ batch + time + batch:time). Mirrors the legacy implementation:
# rank ALL estimable batch slopes by their confidence-limit "badness" and take
# the kth worst (NO significance pre-filter).
.extract_worst_batch <- function(work, spec_type, order_k) {
  sep <- tryCatch(
    stats::lm(.resp ~ 0 + .batch + .batch:.tt, data = work),
    error = function(e) e
  )
  if (inherits(sep, "error")) {
    return(list(batch = NA_character_, est = NA_real_, se = NA_real_,
                p = NA_real_, lo = NA_real_, hi = NA_real_, rmse = NA_real_,
                df = NA_real_, intercept = NA_real_,
                note = paste0("Worst-batch model failed: ", conditionMessage(sep))))
  }

  co <- summary(sep)$coefficients
  dfres <- stats::df.residual(sep)
  rmse <- summary(sep)$sigma

  slope_names <- grep(":\\.tt$", rownames(co), value = TRUE)
  if (length(slope_names) == 0) {
    return(list(batch = NA_character_, est = NA_real_, se = NA_real_,
                p = NA_real_, lo = NA_real_, hi = NA_real_, rmse = rmse,
                df = dfres, intercept = NA_real_,
                note = "No estimable per-batch slopes."))
  }

  est <- co[slope_names, "Estimate"]
  se  <- co[slope_names, "Std. Error"]
  pv  <- co[slope_names, "Pr(>|t|)"]
  moe <- .slope_margin(dfres, se, spec_type)   # spec-aware margin (JMP)
  lo  <- est - moe
  hi  <- est + moe
  batch <- sub("^\\.batch", "", sub(":\\.tt$", "", slope_names))

  # Drop non-estimable slopes (e.g. a batch with a single timepoint).
  ok <- !is.na(est) & !is.na(se)
  if (!any(ok)) {
    return(list(batch = NA_character_, est = NA_real_, se = NA_real_,
                p = NA_real_, lo = NA_real_, hi = NA_real_, rmse = rmse,
                df = dfres, intercept = NA_real_,
                note = "All per-batch slopes non-estimable."))
  }
  est <- est[ok]; se <- se[ok]; pv <- pv[ok]; lo <- lo[ok]; hi <- hi[ok]; batch <- batch[ok]

  # Rank batches worst-first by the relevant confidence limit (all candidates).
  ord <- switch(
    spec_type,
    "upper" = order(hi, decreasing = TRUE),                 # most positive worst
    "lower" = order(lo, decreasing = FALSE),                # most negative worst
    order(pmax(abs(lo), abs(hi)), decreasing = TRUE)        # two-sided default
  )

  # Apply the order-statistic kth-worst selection among the candidates.
  k <- min(order_k, length(ord))
  w <- ord[k]

  short_note <- if (k < order_k)
    paste0("Only ", length(ord), " estimable slope(s); used ", k, "th worst.") else ""

  # Worst batch intercept (its line's value at time 0) from the cell-means model:
  # coefficient ".batch<level>" (the term without the ":.tt" slope suffix).
  int_name  <- paste0(".batch", batch[w])
  intercept <- if (int_name %in% rownames(co)) unname(co[int_name, "Estimate"]) else NA_real_

  list(
    batch = batch[w], est = unname(est[w]), se = unname(se[w]),
    p = unname(pv[w]), lo = unname(lo[w]), hi = unname(hi[w]), rmse = rmse,
    df = dfres, intercept = intercept,
    note = short_note
  )
}

# Standard-normal multiplier for the proposed spec limits / buffer:
#   two-sided attribute -> z_{0.975} ~ 1.96 ; one-sided attribute -> z_{0.95} ~ 1.645.
.z_alpha <- function(spec_type) {
  stats::qnorm(if (identical(spec_type, "two.sided")) 0.975 else 0.95)
}

# Worst-case slope confidence limit used for the degradation projection.
#   upper spec -> upper CL (fastest growth) ; lower spec -> lower CL (fastest loss)
#   two-sided  -> the limit with the larger absolute magnitude.
.worst_ci <- function(lo, hi, spec_type) {
  if (is.na(lo) || is.na(hi)) return(NA_real_)
  switch(spec_type,
    "upper" = hi,
    "lower" = lo,
    if (abs(lo) >= abs(hi)) lo else hi)
}

# Internal Release Limits (item 5). For each provided spec limit, compute the
# release value that keeps the shelf-life projection within spec.
#   * Degradation-facing side (attribute drifts TOWARD that limit): project the
#     drift and back off by the combined prediction uncertainty at shelf life,
#         t_df * sqrt(RMSE^2 + (slope_SE * shelf_life)^2)
#       - LSL, declining slope:  LIRL = LSL - slope*L + t_df*sqrt(...)
#       - USL, increasing slope: UIRL = USL - slope*L - t_df*sqrt(...)
#   * Away side (drifts AWAY from that limit): analytical buffer only, t_df*RMSE
#       - LSL, non-declining:    LIRL = LSL + t_df*RMSE
#       - USL, non-increasing:   UIRL = USL - t_df*RMSE
# The multiplier is the standard-normal z_alpha (1.96 two-sided, 1.645 one-
# sided) -- the SAME multiplier the proposed spec limits use -- so the IRL and
# the proposed limits agree and match the memo methodology. (It is NOT the
# t-multiplier qt(., df), which for finite df runs ~2.0 and previously made the
# IRL buffer inconsistent with the documented z = 1.96.)
# slope/se/rmse/df are the reported model values (pooled RMSE/df for SSSI, so the
# IRL is consistent with the stability table's slope statistics); df is used
# only as an estimability guard. Returns list(LIRL, UIRL); each NA when its
# limit is absent or inputs are unavailable.
.compute_irl <- function(lsl, usl, slope, se, rmse, df, shelf_life, spec_type) {
  out <- list(LIRL = NA_real_, UIRL = NA_real_)
  if (is.na(slope) || is.na(rmse) || is.na(df) || !is.finite(df) || df <= 0) {
    return(out)
  }
  m <- .z_alpha(spec_type)   # 1.96 two-sided / 1.645 one-sided
  L <- shelf_life
  se_pred <- if (is.na(se)) NA_real_ else sqrt(rmse^2 + (se * L)^2)

  if (!is.null(lsl) && length(lsl) == 1 && is.finite(lsl)) {
    out$LIRL <- if (slope < 0) lsl - slope * L + m * se_pred  # facing (declining)
                else            lsl + m * rmse                # away
  }
  if (!is.null(usl) && length(usl) == 1 && is.finite(usl)) {
    out$UIRL <- if (slope > 0) usl - slope * L - m * se_pred  # facing (increasing)
                else            usl - m * rmse                # away
  }
  out
}

# Per-batch pooled slope statistics for a separate-slope group: slope estimate,
# intercept, and the POOLED-error SE / p / CI / RMSE / df for every batch, from
# the cell-means model (.resp ~ 0 + .batch + .batch:.tt). These are the same
# per-batch quantities .extract_worst_batch ranks over -- i.e. what the main
# table would report for whichever batch is selected. Returns a data.frame with
# one row per estimable batch (batch, n, intercept, slope, se, p, lo, hi, rmse,
# df), or NULL.
.all_batch_slopes <- function(work, spec_type) {
  sep <- tryCatch(stats::lm(.resp ~ 0 + .batch + .batch:.tt, data = work),
                  error = function(e) e)
  if (inherits(sep, "error")) return(NULL)
  co    <- summary(sep)$coefficients
  dfres <- stats::df.residual(sep)
  rmse  <- summary(sep)$sigma
  slope_names <- grep(":\\.tt$", rownames(co), value = TRUE)
  if (length(slope_names) == 0) return(NULL)

  batch <- sub("^\\.batch", "", sub(":\\.tt$", "", slope_names))
  est <- co[slope_names, "Estimate"]
  se  <- co[slope_names, "Std. Error"]
  pv  <- co[slope_names, "Pr(>|t|)"]
  moe <- .slope_margin(dfres, se, spec_type)
  int_names <- paste0(".batch", batch)
  intercept <- vapply(int_names,
                      function(nm) if (nm %in% rownames(co)) co[nm, "Estimate"] else NA_real_,
                      numeric(1))
  ns <- as.integer(table(work$.batch)[batch])

  ok <- !is.na(est) & !is.na(se)
  if (!any(ok)) return(NULL)
  data.frame(
    batch = batch[ok], n = ns[ok], intercept = unname(intercept[ok]),
    slope = unname(est[ok]), se = unname(se[ok]), p = unname(pv[ok]),
    lo = unname((est - moe)[ok]), hi = unname((est + moe)[ok]),
    rmse = rmse, df = dfres,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# Per-batch detail table for a separate-slope (SSSI) group (item 6). One row per
# batch showing all the estimates the main table would report IF that batch were
# the selected one: batch-specific slope/intercept with POOLED SE/CI/RMSE/df, and
# the derived degradation / proposed limits / IRL (built via the shared base_row
# so the formulas match the main table exactly). crossing_time uses the batch's
# own individual regression; n is the batch's own observation count. Sorted slope
# descending, then p-value ascending, then crossing time descending.
#   base_row     : the row-builder closure from .fit_stability_group().
#   ind_models   : named list of individual per-batch regressions (for crossing).
.sssi_batch_table <- function(work, spec_type, lsl, usl, t0_time, shelf_life,
                              ind_models, base_row) {
  ab <- .all_batch_slopes(work, spec_type)
  if (is.null(ab) || nrow(ab) == 0) return(NULL)
  rows <- lapply(seq_len(nrow(ab)), function(i) {
    b  <- ab[i, ]
    rb <- base_row(
      intercept = b$intercept, slope = b$slope, slope_SE = b$se,
      slope_p = b$p, slope_CI_lower = b$lo, slope_CI_upper = b$hi,
      rmse = b$rmse, df = b$df
    )
    m  <- ind_models[[b$batch]]
    ct <- if (is.null(m)) NA_real_ else
      compute_crossing_time(m, has_batch = FALSE, spec_type = spec_type,
                            lsl = lsl, usl = usl, t0 = t0_time,
                            shelf_life = shelf_life)
    data.frame(
      batch = b$batch, n = b$n,
      intercept = rb$intercept, slope = rb$slope, slope_SE = rb$slope_SE,
      slope_p = rb$slope_p, slope_CI_lower = rb$slope_CI_lower,
      slope_CI_upper = rb$slope_CI_upper, rmse = rb$rmse, df = rb$df,
      crossing_time = ct,
      value_shelf = rb$value_shelf, value_shelf_lower = rb$value_shelf_lower,
      value_shelf_upper = rb$value_shelf_upper,
      degradation = rb$degradation,
      proposed_LSL = rb$proposed_LSL, proposed_USL = rb$proposed_USL,
      LIRL = rb$LIRL, UIRL = rb$UIRL,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(-out$slope, out$slope_p, -out$crossing_time), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Plotting helpers (.build_plot_data and build_stability_plot) live in
# R/plots.R so the statistical engine and the plotting layer evolve separately.

# Fit the stability model for one analysis group and return a one-row data frame.
# The "batch unit" is the batch column crossed with the pooled poolability
# factors (batch is nested in the poolability factors, mirroring the JMP random
# effect Batch[factor1, factor2] and the legacy batch_strength identifier). So
# batches from different pooled-factor levels remain distinct trend units.
#
# Returns list(summary = <1-row df with spec-limit columns>, plot = <spec|NULL>).
.fit_stability_group <- function(g, label, response_col, time_col, batch_col,
                                 pooled_factors, spec_type, split_note, shelf_life,
                                 lsl = NA_real_, usl = NA_real_) {
  bu_cols <- c(batch_col, pooled_factors)
  bu_cols <- bu_cols[bu_cols %in% names(g)]
  if (length(bu_cols) > 1) {
    batch_unit <- interaction(g[, bu_cols, drop = FALSE], drop = TRUE, sep = "/")
  } else {
    batch_unit <- factor(g[[batch_col]])
  }

  work <- data.frame(
    .resp  = make_response_numeric(g[[response_col]]),
    .tt    = suppressWarnings(as.numeric(as.character(g[[time_col]]))),
    .batch = batch_unit,
    stringsAsFactors = FALSE
  )
  work <- work[stats::complete.cases(work), , drop = FALSE]
  work$.batch <- droplevels(work$.batch)

  # Eligibility rule 1: drop batch units with fewer than STAB_MIN_BATCH_TIMEPOINTS
  # observations in this configuration -- too few points to estimate a trend.
  # Done after the missing-value removal and on the selected batch unit (nested
  # or batch-only), so it reflects the actual points available per batch.
  # Dropped batches are recorded in the group note.
  if (nrow(work) > 0) {
    dropped <- drop_small_batch_units(work)
    work <- dropped$work
    if (length(dropped$dropped) > 0) {
      drop_note <- paste0("Dropped batch(es) with <", STAB_MIN_BATCH_TIMEPOINTS,
                          " timepoints: ", paste(dropped$dropped, collapse = ", "), ".")
      split_note <- if (nzchar(split_note))
        paste(split_note, drop_note, sep = "; ") else drop_note
    }
  }

  # Observed response values at the initial (minimum) timepoint.
  t0_min <- NA_real_; t0_max <- NA_real_
  t0_time <- if (nrow(work) > 0) min(work$.tt, na.rm = TRUE) else 0
  if (nrow(work) > 0) {
    v0 <- work$.resp[work$.tt == t0_time]
    if (length(v0) > 0) { t0_min <- min(v0); t0_max <- max(v0) }
  }
  z_alpha <- .z_alpha(spec_type)

  # base_row builds the result row and appends the proposed spec-limit and
  # degradation columns derived from the slope confidence limits and RMSE.
  base_row <- function(...) {
    r <- data.frame(analysis_group = label, ..., note = split_note,
                    check.names = FALSE, stringsAsFactors = FALSE)
    lo  <- if ("slope_CI_lower" %in% names(r)) r$slope_CI_lower else NA_real_
    hi  <- if ("slope_CI_upper" %in% names(r)) r$slope_CI_upper else NA_real_
    rm  <- if ("rmse" %in% names(r))       r$rmse     else NA_real_
    ic  <- if ("intercept" %in% names(r))  r$intercept else NA_real_
    sp  <- if ("slope" %in% names(r))      r$slope    else NA_real_
    se  <- if ("slope_SE" %in% names(r))   r$slope_SE else NA_real_
    dfv <- if ("df" %in% names(r))         r$df       else NA_real_
    pv  <- if ("slope_p" %in% names(r))    r$slope_p  else NA_real_

    r$value_T0_min <- t0_min
    r$value_T0_max <- t0_max

    # Projected attribute value at the shelf life: point estimate from the
    # reported intercept and slope, bracketed by projecting the slope's lower /
    # upper 95% confidence limits (intercept + shelf_life * slope[/CI]).
    r$value_shelf       <- ic + shelf_life * sp
    r$value_shelf_lower <- ic + shelf_life * lo
    r$value_shelf_upper <- ic + shelf_life * hi

    r$shelf_life   <- shelf_life
    r$z_alpha      <- z_alpha
    r$degradation  <- .worst_ci(lo, hi, spec_type) * shelf_life

    # ICH Q1E: when the slope is NOT statistically significant (p > 0.05), the
    # slope and its SE are treated as zero for the shelf-life limit and IRL
    # projections (a flat, non-degrading profile). The primary proposed_* /
    # LIRL / UIRL use this treatment; the *_signif companions always assume a
    # significant slope, so the researcher can see both regardless. When the
    # slope IS significant (or p is unavailable) the two coincide.
    zero <- !is.na(pv) && pv > 0.05
    lo0 <- if (zero) 0 else lo
    hi0 <- if (zero) 0 else hi
    sp0 <- if (zero) 0 else sp
    se0 <- if (zero) 0 else se

    prop_lsl <- function(l) t0_min + min(0, l) * shelf_life - z_alpha * rm
    prop_usl <- function(h) t0_max + max(0, h) * shelf_life + z_alpha * rm
    r$proposed_LSL        <- prop_lsl(lo0)
    r$proposed_USL        <- prop_usl(hi0)
    r$proposed_LSL_signif <- prop_lsl(lo)
    r$proposed_USL_signif <- prop_usl(hi)

    # Internal Release Limits (item 5), from the reported slope statistics.
    irl0 <- .compute_irl(lsl, usl, sp0, se0, rm, dfv, shelf_life, spec_type)
    irls <- .compute_irl(lsl, usl, sp,  se,  rm, dfv, shelf_life, spec_type)
    r$LIRL        <- irl0$LIRL
    r$UIRL        <- irl0$UIRL
    r$LIRL_signif <- irls$LIRL
    r$UIRL_signif <- irls$UIRL
    r
  }

  # finish() pairs the summary row with the plotting spec (NULL if no model) and
  # appends the expected crossing time (item 2): the earliest time the selected
  # model's confidence band reaches the relevant spec limit, placed just after
  # shelf_life.
  #
  # batch_models: for separate-slope (SSSI) groups, a named list of per-batch
  # individual regressions. When supplied, both the crossing time and the plot
  # band come from each batch's OWN regression and the crossing is the earliest
  # across batches -- matching JMP's per-batch shelf-life estimation for the
  # not-poolable case. Otherwise the single pooled `model` is used (CSCI/CSSI).
  finish <- function(row, model = NULL, has_batch = FALSE, batch_level = NULL,
                     batch_models = NULL, batch_table = NULL) {
    use_indiv <- !is.null(batch_models) && length(batch_models) > 0

    ct <- if (use_indiv) {
      cts <- vapply(batch_models, function(m)
        compute_crossing_time(
          model = m, has_batch = FALSE, spec_type = spec_type,
          lsl = lsl, usl = usl, t0 = t0_time, shelf_life = shelf_life
        ), numeric(1))
      cts <- cts[is.finite(cts)]
      if (length(cts) == 0) NA_real_ else min(cts)
    } else if (is.null(model)) {
      NA_real_
    } else {
      compute_crossing_time(
        model = model, has_batch = has_batch, spec_type = spec_type,
        lsl = lsl, usl = usl, t0 = t0_time, shelf_life = shelf_life,
        batch_level = batch_level
      )
    }

    row$crossing_time <- ct
    nm <- setdiff(names(row), "crossing_time")
    if ("shelf_life" %in% nm) {
      pos <- match("shelf_life", nm)
      row <- row[, append(nm, "crossing_time", after = pos), drop = FALSE]
    }

    plot_spec <- if (use_indiv) {
      .build_plot_data(label, work, model = model, has_batch = TRUE,
                       x_lab = time_col, y_lab = response_col,
                       shelf_life = shelf_life, spec_type = spec_type,
                       batch_models = batch_models)
    } else if (is.null(model)) {
      NULL
    } else {
      .build_plot_data(label, work, model, has_batch, x_lab = time_col,
                       y_lab = response_col, shelf_life = shelf_life,
                       spec_type = spec_type)
    }
    list(summary = row, plot = plot_spec, batch_table = batch_table)
  }

  n_obs <- nrow(work)
  n_batches <- nlevels(work$.batch)

  # Eligibility rule 2: a factor-level combination is analysed only when at
  # least STAB_MIN_BATCH_UNITS batch units survive rule 1. Applied here, inside
  # the per-group fit, so it covers BOTH a non-poolable combination and any
  # sub-group produced by a poolability split, and always counts the very batch
  # unit the model would have used. The row is still returned (with no
  # statistics) so the combination stays visible in the table and its exports
  # instead of silently disappearing.
  if (n_batches < STAB_MIN_BATCH_UNITS) {
    skip_note <- paste0("Not analysed: ", n_batches, " batch unit(s) after ",
                        "dropping batches with <", STAB_MIN_BATCH_TIMEPOINTS,
                        " timepoints; ", STAB_MIN_BATCH_UNITS, " required.")
    split_note <- if (nzchar(split_note))
      paste(split_note, skip_note, sep = "; ") else skip_note
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = NA_real_,
      p_slope = NA_real_, slopes_poolable = NA,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "",
      selected_model = paste0("Not analysed: fewer than ",
                              STAB_MIN_BATCH_UNITS, " batch units"),
      worst_batch = "", order_k = NA_integer_,
      intercept = NA_real_,
      slope = NA_real_, slope_SE = NA_real_, slope_p = NA_real_,
      slope_CI_lower = NA_real_, slope_CI_upper = NA_real_, rmse = NA_real_,
      df = NA_real_
    )))
  }

  if (n_obs < 3 || n_batches < 1) {
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = NA_real_,
      p_slope = NA_real_, slopes_poolable = NA,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "", selected_model = "Insufficient data",
      worst_batch = "", order_k = NA_integer_,
      intercept = NA_real_,
      slope = NA_real_, slope_SE = NA_real_, slope_p = NA_real_,
      slope_CI_lower = NA_real_, slope_CI_upper = NA_real_, rmse = NA_real_,
      df = NA_real_
    )))
  }

  alpha <- get_phase3_alpha(n_batches)

  # Single batch: common slope / common intercept trivially (response ~ time).
  if (n_batches < 2) {
    fit <- stats::lm(.resp ~ .tt, data = work)
    st <- .slope_stats(fit, ".tt", spec_type)
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = alpha,
      p_slope = NA_real_, slopes_poolable = NA,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "CSCI",
      selected_model = "common slope, common intercept (response ~ time)",
      worst_batch = "", order_k = NA_integer_,
      intercept = st$intercept,
      slope = st$est, slope_SE = st$se, slope_p = st$p,
      slope_CI_lower = st$lo, slope_CI_upper = st$hi, rmse = st$rmse,
      df = st$df
    ), fit, has_batch = FALSE))
  }

  additive    <- tryCatch(stats::lm(.resp ~ .batch + .tt, data = work), error = function(e) e)
  interaction <- tryCatch(stats::lm(.resp ~ .batch * .tt, data = work), error = function(e) e)
  if (inherits(additive, "error") || inherits(interaction, "error")) {
    msg <- if (inherits(additive, "error")) conditionMessage(additive) else conditionMessage(interaction)
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = alpha,
      p_slope = NA_real_, slopes_poolable = NA,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "", selected_model = paste0("Model failed: ", msg),
      worst_batch = "", order_k = NA_integer_,
      intercept = NA_real_,
      slope = NA_real_, slope_SE = NA_real_, slope_p = NA_real_,
      slope_CI_lower = NA_real_, slope_CI_upper = NA_real_, rmse = NA_real_,
      df = NA_real_
    )))
  }

  aov_int <- tryCatch(stats::anova(additive, interaction), error = function(e) NULL)
  p_int <- if (!is.null(aov_int) && "Pr(>F)" %in% names(aov_int)) aov_int[2, "Pr(>F)"] else NA_real_

  # Branch A: slopes NOT poolable -> use interaction model; select worst batch.
  if (!is.na(p_int) && p_int <= alpha) {
    order_k <- get_worst_batch_order(n_batches)
    wb <- .extract_worst_batch(work, spec_type, order_k)
    wb_note <- if (nzchar(split_note) && nzchar(wb$note)) paste(split_note, wb$note, sep = "; ")
               else paste0(split_note, wb$note)
    r0 <- base_row(
      n_batches = n_batches, n = n_obs, alpha = alpha,
      p_slope = p_int, slopes_poolable = FALSE,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "SSSI",
      selected_model = "separate slope, separate intercept (response ~ batch + time + batch:time)",
      worst_batch = wb$batch, order_k = order_k,
      intercept = wb$intercept,
      slope = wb$est, slope_SE = wb$se, slope_p = wb$p,
      slope_CI_lower = wb$lo, slope_CI_upper = wb$hi, rmse = wb$rmse,
      df = wb$df
    )
    r0$note <- wb_note
    # SSSI / not poolable: crossing time and plot band come from each batch's
    # own individual regression (earliest crossing), matching JMP. Falls back to
    # the pooled interaction model inside finish() if no batch is estimable.
    ind_models <- .fit_individual_batch_models(work)
    batch_tbl  <- .sssi_batch_table(work, spec_type, lsl, usl, t0_time,
                                    shelf_life, ind_models, base_row)
    return(finish(r0, model = interaction, has_batch = TRUE,
                  batch_level = wb$batch, batch_models = ind_models,
                  batch_table = batch_tbl))
  }

  # Branch B: slopes poolable -> test intercepts (batch main effect).
  common <- tryCatch(stats::lm(.resp ~ .tt, data = work), error = function(e) e)
  if (inherits(common, "error")) {
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = alpha,
      p_slope = p_int, slopes_poolable = TRUE,
      p_intercept = NA_real_, intercepts_poolable = NA,
      model_code = "", selected_model = paste0("Model failed: ", conditionMessage(common)),
      worst_batch = "", order_k = NA_integer_,
      intercept = NA_real_,
      slope = NA_real_, slope_SE = NA_real_, slope_p = NA_real_,
      slope_CI_lower = NA_real_, slope_CI_upper = NA_real_, rmse = NA_real_,
      df = NA_real_
    )))
  }

  aov_batch <- tryCatch(stats::anova(common, additive), error = function(e) NULL)
  p_batch <- if (!is.null(aov_batch) && "Pr(>F)" %in% names(aov_batch)) aov_batch[2, "Pr(>F)"] else NA_real_

  if (!is.na(p_batch) && p_batch <= alpha) {
    # Intercepts NOT poolable -> common slope, separate intercept.
    st <- .slope_stats(additive, ".tt", spec_type)
    return(finish(base_row(
      n_batches = n_batches, n = n_obs, alpha = alpha,
      p_slope = p_int, slopes_poolable = TRUE,
      p_intercept = p_batch, intercepts_poolable = FALSE,
      model_code = "CSSI",
      selected_model = "common slope, separate intercept (response ~ batch + time)",
      worst_batch = "", order_k = NA_integer_,
      intercept = st$intercept,
      slope = st$est, slope_SE = st$se, slope_p = st$p,
      slope_CI_lower = st$lo, slope_CI_upper = st$hi, rmse = st$rmse,
      df = st$df
    ), additive, has_batch = TRUE))
  }

  # Intercepts poolable -> common slope, common intercept.
  st <- .slope_stats(common, ".tt", spec_type)
  finish(base_row(
    n_batches = n_batches, n = n_obs, alpha = alpha,
    p_slope = p_int, slopes_poolable = TRUE,
    p_intercept = p_batch, intercepts_poolable = TRUE,
    model_code = "CSCI",
    selected_model = "common slope, common intercept (response ~ time)",
    worst_batch = "", order_k = NA_integer_,
    intercept = st$intercept,
    slope = st$est, slope_SE = st$se, slope_p = st$p,
    slope_CI_lower = st$lo, slope_CI_upper = st$hi, rmse = st$rmse,
    df = st$df
  ), common, has_batch = FALSE)
}

# Main entry point. Returns list(summary = <data.frame, one row per analysis
# group, including proposed spec-limit and degradation columns>,
# plots = <named list of plot specs for groups with a fitted model>).
#
# batch_unit_mode controls the trend "batch unit":
#   "nested"     -> batch crossed with the pooled poolability factors
#                   (batch nested in pf1 x ... x pfn; matches JMP Batch[factors]).
#   "batch_only" -> the batch column alone is the trend unit.
#
# shelf_life: user-supplied numeric (optional). When NULL/NA/<=0, the default
#   max(time observed) + 12 is used.
# lsl, usl: optional user spec limits drawn as dotted lines on every plot and
#   included in the shared y-axis range.
run_stability_analysis <- function(df, response_col, time_col, batch_col,
                                   poolable, nonpoolable, poolability_summary,
                                   spec_type = "two.sided", pool_alpha = 0.05,
                                   batch_unit_mode = c("nested", "batch_only"),
                                   shelf_life = NULL, lsl = NULL, usl = NULL) {
  batch_unit_mode <- match.arg(batch_unit_mode)
  if (is.null(response_col) || !nzchar(response_col)) stop("Select a response variable.")
  if (is.null(time_col))  stop("No time column detected.")
  if (is.null(batch_col)) stop("No batch column detected.")

  # Resolve shelf life: user value if valid, else max observed time + 12.
  all_time <- suppressWarnings(as.numeric(as.character(df[[time_col]])))
  max_time <- if (all(is.na(all_time))) NA_real_ else max(all_time, na.rm = TRUE)
  shelf_life_used <- if (!is.null(shelf_life) && length(shelf_life) == 1 &&
                         is.finite(shelf_life) && shelf_life > 0) {
    as.numeric(shelf_life)
  } else {
    max_time + 12
  }

  # Normalise the optional spec limits once; used for the crossing time (item 2)
  # inside each group fit and for the shared plot scaling further below.
  lsl_v <- if (!is.null(lsl) && length(lsl) == 1 && is.finite(lsl)) as.numeric(lsl) else NA_real_
  usl_v <- if (!is.null(usl) && length(usl) == 1 && is.finite(usl)) as.numeric(usl) else NA_real_

  base_labels <- .group_labels(df, nonpoolable)
  base_groups <- split(seq_len(nrow(df)), base_labels)
  # Number-aware group order (e.g. 5 mg before 10 mg) instead of text order.
  base_group_names <- names(base_groups)[natural_order_split(names(base_groups))]

  rows <- list()
  plots <- list()
  batch_tables <- list()   # per-batch detail for SSSI groups (item 6)
  for (bg in base_group_names) {
    sub <- df[base_groups[[bg]], , drop = FALSE]

    split_factors <- determine_split_factors(poolability_summary, bg, poolable, pool_alpha)
    # Keep only factors that actually vary within this base group.
    if (length(split_factors) > 0) {
      split_factors <- split_factors[vapply(
        split_factors,
        function(f) f %in% names(sub) && length(unique(sub[[f]][!is.na(sub[[f]])])) >= 2,
        logical(1)
      )]
    }

    split_note <- if (length(split_factors) > 0)
      paste0("Split by: ", paste(split_factors, collapse = ", ")) else ""

    # Pooled poolability factors (poolable, so NOT used to split) become part of
    # the batch unit so batches are nested within them, matching JMP. In
    # "batch_only" mode the batch column alone is used as the trend unit.
    pooled_factors <- if (identical(batch_unit_mode, "nested")) {
      pf <- setdiff(poolable, split_factors)
      pf[pf %in% names(sub)]
    } else {
      character(0)
    }

    if (length(split_factors) == 0) {
      analysis_groups <- list(list(label = bg, data = sub))
    } else {
      sub_labels <- apply(sub[, split_factors, drop = FALSE], 1,
                          function(r) paste(r, collapse = " | "))
      parts <- split(seq_len(nrow(sub)), sub_labels)
      part_names <- names(parts)[natural_order_split(names(parts))]
      analysis_groups <- lapply(part_names, function(p) {
        list(label = paste0(bg, " | ", p), data = sub[parts[[p]], , drop = FALSE])
      })
    }

    for (ag in analysis_groups) {
      res <- .fit_stability_group(
        g = ag$data, label = ag$label,
        response_col = response_col, time_col = time_col, batch_col = batch_col,
        pooled_factors = pooled_factors,
        spec_type = spec_type, split_note = split_note,
        shelf_life = shelf_life_used,
        lsl = lsl_v, usl = usl_v
      )
      rows[[length(rows) + 1]] <- res$summary
      if (!is.null(res$plot)) plots[[res$plot$label]] <- res$plot
      if (!is.null(res$batch_table)) batch_tables[[ag$label]] <- res$batch_table
    }
  }

  out <- .bind_rows_fill(rows)
  if (nrow(out) == 0) {
    out <- data.frame(message = "No stability results generated.",
                      stringsAsFactors = FALSE, check.names = FALSE)
  }

  # ---- Shared plot scales: same x-axis (-1 .. shelf_life) and y-axis -------
  # (lsl_v / usl_v were normalised above, before the group loop.)
  if (length(plots) > 0) {
    # The shared y-axis is driven by what has to be readable in every plot:
    # the observed points, the fitted lines and the spec limits. The
    # confidence-BAND edges are deliberately excluded -- a single band fanning
    # out at the projection horizon would otherwise stretch the axis for all
    # plots and squeeze the data into a thin strip. Bands simply run off the
    # top/bottom of the panel instead, which coord_cartesian() clips cleanly
    # without dropping any data.
    yvals <- numeric(0)
    for (s in plots) {
      yvals <- c(yvals, s$points$response, s$fits$fit)
    }
    yvals <- c(yvals, lsl_v, usl_v)
    yvals <- yvals[is.finite(yvals)]

    y_limits <- if (length(yvals) > 0) {
      yr <- range(yvals)
      pad <- diff(yr) * 0.05
      if (!is.finite(pad) || pad == 0) pad <- 1
      c(yr[1] - pad, yr[2] + pad)
    } else NULL

    x_limits <- c(-1, shelf_life_used)

    for (nm in names(plots)) {
      plots[[nm]]$x_limits <- x_limits
      plots[[nm]]$y_limits <- y_limits
      plots[[nm]]$lsl <- lsl_v
      plots[[nm]]$usl <- usl_v
      # Internal release limits for this group (item 7): short green markers near
      # T0, drawn only when the user enables the toggle. Matched by group label.
      ri <- if ("analysis_group" %in% names(out)) which(out$analysis_group == nm) else integer(0)
      plots[[nm]]$lirl <- if (length(ri) && "LIRL" %in% names(out)) out$LIRL[ri[1]] else NA_real_
      plots[[nm]]$uirl <- if (length(ri) && "UIRL" %in% names(out)) out$UIRL[ri[1]] else NA_real_
    }
  }

  list(summary = out, plots = plots, batch_tables = batch_tables,
       shelf_life = shelf_life_used, lsl = lsl_v, usl = usl_v)
}
