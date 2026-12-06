# -----------------------------------------------------------------------------
# Stability App - plotting
#
# Builds the per-group stability trend plots used on the Stability tab and in
# the PNG / ZIP downloads. Kept separate from the statistical engine
# (stability.R) so the plotting layer can evolve independently.
#
#   * .build_plot_data():    assemble observed points + fitted line + band data
#                            for one analysis group (projected to shelf life).
#   * build_stability_plot(): render a ggplot from a plot spec. Spec limits and
#                            internal release limits are drawn as equal-length
#                            dotted segments from T0, each labelled with its
#                            value to one decimal place (USL/LSL outside the
#                            line, UIRL/LIRL inside it).
#
# These functions are sourced by global.R (and the defensive loader in
# server.R) alongside the other R/ helpers; they are called at run time, so the
# alphabetical source order relative to stability.R does not matter.
# -----------------------------------------------------------------------------

# Reference-line colours: specification limits vs internal release limits.
.STAB_SPEC_COLOUR <- "firebrick"
.STAB_IRL_COLOUR  <- "#2e7d32"

# Per-batch aesthetics, chosen to mirror JMP's stability graphs: a saturated
# red / green / blue palette and hollow marker shapes (open circle, triangle-up,
# triangle-down, ...). Both are recycled when a group holds more batch units than
# there are entries, so the plot never fails on a many-batch group.
.STAB_BATCH_COLOURS <- c("#D62728", "#2CA02C", "#1F77B4", "#FF7F0E",
                         "#9467BD", "#8C564B", "#E377C2", "#7F7F7F",
                         "#BCBD22", "#17BECF")
.STAB_BATCH_SHAPES  <- c(1, 2, 6, 0, 5, 3, 4, 8, 7, 9)

# Pooled (single-line) fit colour: a dark neutral grey, matching JMP's common
# regression line rather than a tinted series colour.
.STAB_FIT_COLOUR <- "grey20"

# Recycle a palette/shape pool across `batches`, returning a named vector keyed
# by batch so scale_*_manual draws every level even past the pool length.
.stab_scale_values <- function(batches, pool) {
  n <- length(batches)
  if (n == 0) return(stats::setNames(pool[0], character(0)))
  stats::setNames(pool[((seq_len(n) - 1) %% length(pool)) + 1], batches)
}

# ICH Q1E confidence-band t-multiplier, mirroring the slope-CI margin in
# stability.R: two-sided spec -> qt(0.975, df); one-sided spec -> qt(0.95, df).
.band_mult <- function(df, spec_type) {
  p <- if (identical(spec_type, "two.sided")) 0.975 else 0.95
  stats::qt(p, df = df)
}

# Given the fitted mean, its SE, the t-multiplier and the spec side, return the
# lower / upper edges of the plotted confidence band. Shared by the plot band
# (.build_plot_data) and the crossing-time solver (compute_crossing_time) so the
# drawn band and the reported crossing time are always mathematically identical:
#   * two-sided -> symmetric   [fit - m, fit + m]
#   * upper     -> upper edge only (lower edge is the fit line)
#   * lower     -> lower edge only (upper edge is the fit line)
.band_edges <- function(fit, se, mult, spec_type) {
  margin <- mult * se
  if (identical(spec_type, "upper")) {
    list(lower = fit,          upper = fit + margin)
  } else if (identical(spec_type, "lower")) {
    list(lower = fit - margin, upper = fit)
  } else {
    list(lower = fit - margin, upper = fit + margin)
  }
}

# Build the per-group plotting data: observed points plus a fitted line and the
# ICH Q1E confidence band of the mean response from the selected model.
#
# Band (matching the ICH Q1E shelf-life convention and the slope-CI margin used
# in the results table):
#   * two-sided spec -> symmetric 95% band:  fit +/- qt(0.975, df) * SE[fit]
#   * upper spec     -> one-sided upper 95% limit only:  fit + qt(0.95, df) * SE
#   * lower spec     -> one-sided lower 95% limit only:  fit - qt(0.95, df) * SE
# SE[fit] is the standard error of the fitted mean (predict(se.fit = TRUE)),
# which already accounts for intercept and slope uncertainty and their
# covariance. df is the model residual degrees of freedom.
#
# The fitted line/band is projected across the full x-axis (0 .. shelf_life) so
# every plot can share the same x-scale and show the shelf-life projection.
#
# batch_models: optional named list of per-batch individual regressions (one lm
# per batch level). When supplied (the SSSI / not-poolable case, matching JMP),
# each batch's line and band are drawn from ITS OWN regression (own RMSE and df)
# instead of the pooled model, so the plot agrees with the crossing time.
.build_plot_data <- function(label, work, model, has_batch, x_lab, y_lab,
                             shelf_life, spec_type = "two.sided",
                             batch_models = NULL) {
  pts <- data.frame(
    time = work$.tt, response = work$.resp,
    batch = as.character(work$.batch), stringsAsFactors = FALSE
  )

  t_lo <- min(c(0, work$.tt), na.rm = TRUE)
  t_hi <- max(c(work$.tt, shelf_life), na.rm = TRUE)
  times <- seq(t_lo, t_hi, length.out = 120)

  # Individual per-batch bands (SSSI): each batch drawn from its own regression.
  if (!is.null(batch_models) && length(batch_models) > 0) {
    fit_list <- list()
    for (bl in names(batch_models)) {
      m  <- batch_models[[bl]]
      ps <- .predict_fit_se(m, times, has_batch = FALSE)
      if (is.null(ps)) next
      dfb <- tryCatch(stats::df.residual(m), error = function(e) NA_real_)
      if (!is.finite(dfb) || dfb <= 0) dfb <- 1e6
      eb <- .band_edges(ps$fit, ps$se, .band_mult(dfb, spec_type), spec_type)
      fit_list[[bl]] <- data.frame(
        time = times, fit = ps$fit, lower = eb$lower, upper = eb$upper,
        batch = bl, stringsAsFactors = FALSE
      )
    }
    if (length(fit_list) > 0) {
      fits <- do.call(rbind, fit_list)
      return(list(label = label, points = pts, fits = fits, has_batch = TRUE,
                  x_lab = x_lab, y_lab = y_lab))
    }
  }

  if (has_batch) {
    grid <- expand.grid(
      .tt = times,
      .batch = factor(levels(work$.batch), levels = levels(work$.batch))
    )
  } else {
    grid <- data.frame(.tt = times)
  }

  pr <- tryCatch(stats::predict(model, newdata = grid, se.fit = TRUE),
                 error = function(e) NULL)
  if (is.null(pr)) return(NULL)

  # ICH Q1E margin: t-multiplier (spec-sidedness-aware) times the SE of the fit.
  dfres <- tryCatch(stats::df.residual(model), error = function(e) NA_real_)
  if (!is.finite(dfres) || dfres <= 0) dfres <- 1e6  # -> qt approaches qnorm
  mult   <- .band_mult(dfres, spec_type)
  fit    <- as.numeric(pr$fit)

  # One-sided specs draw only the spec-facing limit; the other edge is the fit
  # line so the shaded ribbon covers just the relevant confidence region. The
  # edges come from the shared .band_edges() helper (same math as the crossing
  # time / release-limit solvers).
  edges <- .band_edges(fit, as.numeric(pr$se.fit), mult, spec_type)
  lower <- edges$lower
  upper <- edges$upper

  fits <- data.frame(
    time  = grid$.tt,
    fit   = fit,
    lower = lower,
    upper = upper,
    batch = if (has_batch) as.character(grid$.batch) else "(all)",
    stringsAsFactors = FALSE
  )

  list(label = label, points = pts, fits = fits, has_batch = has_batch,
       x_lab = x_lab, y_lab = y_lab)
}

# Fit an individual simple regression (.resp ~ .tt) for each batch level in
# `work`. Used for the SSSI / not-poolable case so each batch's shelf life and
# confidence band come from its OWN regression (own residual error and df),
# mirroring JMP's per-batch shelf-life estimation. Batches without an estimable
# error term (fewer than 3 points or a single timepoint -> df <= 0) are skipped.
# Returns a named list of lm models (names = batch levels); possibly empty.
.fit_individual_batch_models <- function(work) {
  models <- list()
  for (bl in levels(work$.batch)) {
    d <- work[work$.batch == bl, , drop = FALSE]
    if (nrow(d) < 3 || length(unique(d$.tt)) < 2) next
    m <- tryCatch(stats::lm(.resp ~ .tt, data = d), error = function(e) NULL)
    if (!is.null(m)) {
      dfb <- tryCatch(stats::df.residual(m), error = function(e) 0)
      if (is.finite(dfb) && dfb > 0) models[[bl]] <- m
    }
  }
  models
}

# Predict the fitted mean and its SE at time(s) `times` for the selected model,
# optionally for a specific batch level (models with a .batch term). Returns
# list(fit, se) or NULL if prediction fails.
.predict_fit_se <- function(model, times, has_batch, batch_level = NULL) {
  grid <- if (isTRUE(has_batch)) {
    data.frame(
      .tt    = times,
      .batch = factor(rep(batch_level, length(times)),
                      levels = model$xlevels[[".batch"]])
    )
  } else {
    data.frame(.tt = times)
  }
  pr <- tryCatch(stats::predict(model, newdata = grid, se.fit = TRUE),
                 error = function(e) NULL)
  if (is.null(pr)) return(NULL)
  list(fit = as.numeric(pr$fit), se = as.numeric(pr$se.fit))
}

# First time on the grid `ts` at which `vals` reaches `target`, refined with
# uniroot between the bracketing grid points using edge_at() (a single-time
# evaluator of the same band edge). direction: "up" -> first vals >= target;
# "down" -> first vals <= target. NA if it never reaches the target on the grid.
.first_cross <- function(ts, vals, target, direction, edge_at) {
  ok  <- is.finite(vals)
  hit <- if (identical(direction, "up")) (vals >= target) else (vals <= target)
  idx <- which(hit & ok)
  if (length(idx) == 0) return(NA_real_)
  i <- idx[1]
  if (i == 1) return(ts[1])           # already at/over the limit at study start
  g <- function(t) edge_at(t) - target
  tryCatch(stats::uniroot(g, lower = ts[i - 1], upper = ts[i])$root,
           error = function(e) ts[i])
}

# Expected crossing time (ICH Q1E): the earliest time at which the selected
# model's confidence band reaches the relevant spec limit.
#   * upper spec -> upper band vs USL
#   * lower spec -> lower band vs LSL
#   * two-sided  -> earliest of the two
# For models with a batch term, every batch is checked and the earliest-crossing
# batch governs, EXCEPT when a specific worst batch is supplied (SSSI), in which
# case only that batch's band is used.
#
# The crossing is reported HOWEVER FAR OUT IT LIES -- there is no in-horizon
# threshold that blanks a late crossing. The search grid is dense over
# [t0, search_mult * shelf life], where crossings normally occur, then continues
# on a geometric grid out to max_mult * shelf life; `.first_cross()` refines the
# hit with uniroot either way, so the coarse tail costs no accuracy. Note that a
# confidence band widens with time, so a flat or improving trend still reaches
# the limit eventually and now reports that (large) time instead of a blank.
# NA is returned only when the required spec limit is absent, when there is no
# model, or when the band has still not reached the limit by max_mult shelf
# lives (a practical numeric bound, not a reporting threshold).
compute_crossing_time <- function(model, has_batch, spec_type, lsl, usl,
                                  t0, shelf_life, batch_level = NULL,
                                  search_mult = 3, n_grid = 512,
                                  max_mult = 100, n_tail = 240) {
  if (is.null(model)) return(NA_real_)
  lsl <- suppressWarnings(as.numeric(lsl))
  usl <- suppressWarnings(as.numeric(usl))
  sl  <- suppressWarnings(as.numeric(shelf_life))
  if (!is.finite(sl) || sl <= 0) return(NA_real_)

  want_upper <- spec_type %in% c("upper", "two.sided") && is.finite(usl)
  want_lower <- spec_type %in% c("lower", "two.sided") && is.finite(lsl)
  if (!want_upper && !want_lower) return(NA_real_)

  lo <- if (is.finite(t0)) t0 else 0
  hi <- max(sl * search_mult, sl + 1)
  ts <- seq(lo, hi, length.out = n_grid)
  # Geometric tail: keeps the early grid fine while still catching crossings
  # far beyond the shelf life.
  hi_max <- sl * max_mult
  if (is.finite(hi_max) && hi_max > hi && hi > 0) {
    ts <- c(ts, exp(seq(log(hi), log(hi_max), length.out = n_tail))[-1])
  }

  dfres <- tryCatch(stats::df.residual(model), error = function(e) NA_real_)
  if (!is.finite(dfres) || dfres <= 0) dfres <- 1e6
  mult <- .band_mult(dfres, spec_type)

  levels_to_check <- if (isTRUE(has_batch)) {
    if (!is.null(batch_level)) batch_level else model$xlevels[[".batch"]]
  } else {
    list(NULL)
  }

  best <- Inf
  for (bl in levels_to_check) {
    ps <- .predict_fit_se(model, ts, has_batch, bl)
    if (is.null(ps)) next
    edges <- .band_edges(ps$fit, ps$se, mult, spec_type)
    edge_at <- function(side) function(t) {
      p1 <- .predict_fit_se(model, t, has_batch, bl)
      if (is.null(p1)) return(NA_real_)
      .band_edges(p1$fit, p1$se, mult, spec_type)[[side]]
    }
    if (want_upper) {
      ct <- .first_cross(ts, edges$upper, usl, "up", edge_at("upper"))
      if (is.finite(ct)) best <- min(best, ct)
    }
    if (want_lower) {
      ct <- .first_cross(ts, edges$lower, lsl, "down", edge_at("lower"))
      if (is.finite(ct)) best <- min(best, ct)
    }
  }
  if (is.infinite(best)) NA_real_ else best
}

# Thin solid path joining one batch unit's OBSERVED points in time order, so the
# points belonging to the same batch can be traced by eye alongside the fitted
# trend. Styled to match JMP's stability graphs: a thin solid line in the batch
# colour, thinner than the fitted regression line and distinguishable from it by
# its zig-zag through the raw points (the fit is straight).
#
# Replicate measurements at the same timepoint are averaged first. Joining the
# raw replicates instead would make the path jump vertically at every timepoint
# that has more than one value, which obscures exactly the trace this is meant
# to provide; the points themselves are still all plotted, unaveraged.
.observed_path_layer <- function(pts) {
  if (!is.data.frame(pts) || nrow(pts) == 0) return(NULL)
  keep <- is.finite(pts$time) & is.finite(pts$response)
  d <- pts[keep, , drop = FALSE]
  if (nrow(d) == 0) return(NULL)

  key <- paste(d$batch, d$time, sep = "\r")
  agg <- stats::aggregate(list(response = d$response), by = list(key = key),
                          FUN = mean)
  parts <- do.call(rbind, strsplit(agg$key, "\r", fixed = TRUE))
  path <- data.frame(
    batch    = parts[, 1],
    time     = as.numeric(parts[, 2]),
    response = agg$response,
    stringsAsFactors = FALSE
  )
  # A batch seen at a single timepoint has no path to draw.
  n_times <- table(path$batch)
  path <- path[path$batch %in% names(n_times)[n_times >= 2], , drop = FALSE]
  if (nrow(path) == 0) return(NULL)
  path <- path[order(path$batch, path$time), , drop = FALSE]

  # A solid thin line; it feeds the legend so each key shows the JMP-style
  # line-plus-marker glyph.
  ggplot2::geom_line(
    data = path,
    ggplot2::aes(x = time, y = response, group = batch, colour = batch),
    linewidth = 0.5, alpha = 0.9
  )
}

# Render a ggplot from a plot spec produced by .build_plot_data().
# annotate = TRUE adds a title (attribute) and subtitle (factor-level
# combination) so a downloaded PNG is self-describing when shared. On-screen
# plots use annotate = FALSE because the surrounding UI already shows this text.
# label_limits = TRUE prints each reference line's value (USL = ..., LIRL = ...)
# beside it; FALSE draws the same lines without the text, for users who find the
# labels cluttered. The lines themselves are unaffected by this toggle.
build_stability_plot <- function(spec, annotate = FALSE, show_irl = FALSE,
                                 label_limits = TRUE) {
  if (is.null(spec)) return(NULL)
  pts <- spec$points
  fits <- spec$fits

  # Batch levels drive the colour / shape scales. Order them numerically where
  # the labels are "number + unit" (natural_sort), else alphabetically, so the
  # legend reads 2.5 mg, 5 mg, 10 mg rather than 10 mg, 2.5 mg, 5 mg.
  batches <- if (exists("natural_sort", mode = "function")) {
    natural_sort(pts$batch)
  } else {
    sort(unique(as.character(pts$batch)))
  }
  batches  <- batches[!is.na(batches)]
  col_vals <- .stab_scale_values(batches, .STAB_BATCH_COLOURS)
  shp_vals <- .stab_scale_values(batches, .STAB_BATCH_SHAPES)

  p <- ggplot2::ggplot()
  if (isTRUE(spec$has_batch)) {
    p <- p +
      ggplot2::geom_ribbon(
        data = fits,
        ggplot2::aes(x = time, ymin = lower, ymax = upper, group = batch, fill = batch),
        alpha = 0.12, colour = NA
      ) +
      .observed_path_layer(pts) +
      ggplot2::geom_line(
        data = fits,
        ggplot2::aes(x = time, y = fit, group = batch, colour = batch),
        linewidth = 0.7
      ) +
      ggplot2::geom_point(
        data = pts,
        ggplot2::aes(x = time, y = response, colour = batch, shape = batch),
        size = 2.1, stroke = 0.9, fill = NA
      )
  } else {
    p <- p +
      ggplot2::geom_ribbon(
        data = fits,
        ggplot2::aes(x = time, ymin = lower, ymax = upper),
        alpha = 0.2, fill = "grey50"
      ) +
      .observed_path_layer(pts) +
      ggplot2::geom_line(
        data = fits,
        ggplot2::aes(x = time, y = fit),
        colour = .STAB_FIT_COLOUR, linewidth = 0.9
      ) +
      ggplot2::geom_point(
        data = pts,
        ggplot2::aes(x = time, y = response, colour = batch, shape = batch),
        size = 2.1, stroke = 0.9, fill = NA
      )
  }

  # A shared `name` across the colour / fill / shape scales merges them into one
  # JMP-style "Legend" whose keys carry both the batch colour and marker shape.
  # The fill scale is added only when per-batch ribbons are actually drawn
  # (has_batch); the pooled case fills its single band a fixed grey, so adding a
  # fill scale there would warn about unused levels.
  p <- p +
    ggplot2::scale_colour_manual(values = col_vals, name = "Legend") +
    ggplot2::scale_shape_manual(values = shp_vals, name = "Legend")
  if (isTRUE(spec$has_batch)) {
    p <- p + ggplot2::scale_fill_manual(values = col_vals, name = "Legend")
  }
  p <- p +
    ggplot2::labs(x = spec$x_lab, y = spec$y_lab) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      legend.position  = "right",
      legend.title     = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )

  # For downloads, embed the attribute (title) and factor-level combination
  # (subtitle) so the PNG is self-describing. On-screen plots omit this because
  # the UI prints the same information above the plot.
  if (isTRUE(annotate)) {
    attr_lab  <- if (!is.null(spec$y_lab)) spec$y_lab else "Response"
    group_lab <- if (!is.null(spec$label) && nzchar(spec$label)) spec$label else "ALL"
    group_txt <- if (identical(group_lab, "ALL"))
      "All data (no factor-level split)" else paste0("Factor-level combination: ", group_lab)
    p <- p +
      ggplot2::labs(title = paste0("Attribute: ", attr_lab), subtitle = group_txt) +
      ggplot2::theme(
        plot.title    = ggplot2::element_text(size = 12, face = "bold"),
        plot.subtitle = ggplot2::element_text(size = 11, colour = "grey30")
      )
  }

  # Right edge of the shared x range; also the end of every reference line.
  x_hi <- if (!is.null(spec$x_limits)) spec$x_limits[2]
          else max(c(fits$time, pts$time), na.rm = TRUE)

  # Reference limits: spec limits (firebrick) and, when toggled on, the
  # internal release limits (green). Both kinds are drawn as dotted segments
  # over the SAME span -- from T0 (x = 0) to the right edge -- so neither is
  # mistaken for the other, and each carries its value to one decimal place.
  #
  # Label side (`vjust`, in text-height units so the gap is independent of the
  # y scale): spec limits are labelled on the OUTER side of their line (USL
  # above, LSL below) and the IRLs on the INNER side (UIRL below, LIRL above).
  # A spec label therefore can never collide with its matching IRL label even
  # when the two values are nearly identical. All labels are left-aligned at
  # x = 0 rather than the panel edge, keeping them clear of the y axis.
  lim <- data.frame(value = numeric(0), label = character(0),
                    colour = character(0), vjust = numeric(0),
                    stringsAsFactors = FALSE)
  add_limit <- function(d, value, tag, colour, vjust) {
    if (is.null(value) || length(value) != 1) return(d)
    value <- suppressWarnings(as.numeric(value))
    if (!is.finite(value)) return(d)
    rbind(d, data.frame(
      value  = value,
      label  = sprintf("%s = %.1f", tag, value),
      colour = colour, vjust = vjust, stringsAsFactors = FALSE
    ))
  }
  lim <- add_limit(lim, spec$usl, "USL", .STAB_SPEC_COLOUR, -0.45)
  lim <- add_limit(lim, spec$lsl, "LSL", .STAB_SPEC_COLOUR,  1.45)
  if (isTRUE(show_irl)) {
    lim <- add_limit(lim, spec$uirl, "UIRL", .STAB_IRL_COLOUR,  1.45)
    lim <- add_limit(lim, spec$lirl, "LIRL", .STAB_IRL_COLOUR, -0.45)
  }
  if (nrow(lim) > 0 && is.finite(x_hi)) {
    lim$x0 <- 0
    lim$x1 <- x_hi
    p <- p +
      ggplot2::geom_segment(
        data = lim,
        ggplot2::aes(x = x0, xend = x1, y = value, yend = value),
        linetype = "dotted", colour = lim$colour, linewidth = 0.7,
        inherit.aes = FALSE
      )
    # The value labels are optional (label_limits); the lines above always draw.
    # geom_label (borderless, translucent white fill) rather than geom_text: the
    # inner labels land in the densest part of the plot at T0, where plain text
    # would be read over the observed points.
    if (isTRUE(label_limits)) {
      p <- p +
        ggplot2::geom_label(
          data = lim,
          ggplot2::aes(x = x0, y = value, label = label, vjust = vjust),
          colour = lim$colour, hjust = 0, size = 3.1, fontface = "bold",
          fill = grDevices::rgb(1, 1, 1, 0.72), linewidth = 0,
          label.padding = ggplot2::unit(0.1, "lines"),
          label.r = ggplot2::unit(0, "lines"),
          inherit.aes = FALSE, show.legend = FALSE
        )
    }
  }

  # Fixed x-axis step size of 3 (breaks at 0, 3, 6, ...) so every plot uses the
  # same time grid. Breaks are generated across the shared x range.
  if (is.finite(x_hi)) {
    p <- p + ggplot2::scale_x_continuous(
      breaks = seq(0, ceiling(x_hi / 3) * 3, by = 3)
    )
  }

  # Shared axis scales so all plots are directly comparable.
  xlim <- if (!is.null(spec$x_limits)) spec$x_limits else NULL
  ylim <- if (!is.null(spec$y_limits)) spec$y_limits else NULL
  p + ggplot2::coord_cartesian(xlim = xlim, ylim = ylim)
}
