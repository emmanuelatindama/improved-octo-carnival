# -----------------------------------------------------------------------------
# Stability App - "Stability Analysis Problems" diagnostic layer
#
# Self-contained. This file READS the values the stability engine already
# returns (summary, plots, batch_tables) and derives a diagnostic view from
# them. It changes nothing in the analysis: the Stability tab, the downloads
# and the Word memo keep reporting exactly what they reported before, including
# a crossing time of 0 when a thin batch produces one. The resolution lives
# only on the Problems tab.
#
# The problem it detects
# ----------------------
# For a separate-slope (SSSI) group the reported crossing time is the EARLIEST
# across the batches, each from its own individual regression. A batch measured
# at exactly 3 timepoints has 3 observations and 2 parameters, so its own
# regression has residual df = 1, where qt(0.975, 1) = 12.71 against 2.78 at
# df = 4. Its confidence band can be ~9 response units wide and already touch a
# spec limit at T0, which makes the group's crossing time 0 (or implausibly
# early) on almost no information.
#
# The resolution offered here
# ---------------------------
# Recompute the group's earliest crossing using only batches whose own
# regression has residual df >= STAB_PROBLEM_MIN_DF, and redraw the group with
# the thin batches removed. Nothing is refitted: each batch's own crossing time
# is already in batch_tables, and each batch's own line and band are already in
# the group's plot spec, so this is a filter over existing results.
#
# A batch's own residual df is (observations - 2), the two parameters being the
# intercept and the slope of .resp ~ .tt fitted per batch by
# .fit_individual_batch_models().
#
#   * stability_problem_groups():       detect affected groups
#   * stability_problem_table():        the resolution table (affected only)
#   * stability_problem_plot_spec():    a group's spec filtered to sturdy batches
#   * build_stability_problem_plot():   render it, captioned
#   * build_stability_problem_report(): everything the tab needs, in one call
#   * stability_problem_explanation():  the prose shown above the results
# -----------------------------------------------------------------------------

# Residual df a batch's own regression needs before it may govern the group's
# earliest crossing time. df >= 2 means at least 4 observations.
STAB_PROBLEM_MIN_DF <- 2

# Message shown when a run is clean.
STAB_PROBLEM_NONE <- "No issues encountered in this run."

# TRUE when two crossing times differ meaningfully (NA-safe).
.prob_differs <- function(a, b) {
  if (is.na(a) && is.na(b)) return(FALSE)
  if (is.na(a) || is.na(b)) return(TRUE)
  abs(a - b) > 1e-8
}

.prob_fmt_t <- function(x) {
  if (is.na(x)) "not reached" else formatC(x, format = "f", digits = 1)
}

# Detect the affected groups in one response's engine output.
#
#   res : the list returned by run_stability_analysis()
#         (uses $batch_tables and, for labels, $summary)
#
# Returns a list of records, one per affected group:
#   group, governing_batch, governing_n, governing_df,
#   crossing_all (as reported), crossing_fixed (resolution),
#   excluded (thin batch names), kept (sturdy batch names)
stability_problem_groups <- function(res, min_df = STAB_PROBLEM_MIN_DF) {
  out <- list()
  if (!is.list(res)) return(out)
  bts <- res$batch_tables
  if (!is.list(bts) || length(bts) == 0) return(out)

  for (g in names(bts)) {
    bt <- bts[[g]]
    if (!is.data.frame(bt) || nrow(bt) == 0) next
    if (!all(c("batch", "n", "crossing_time") %in% names(bt))) next

    own_df <- suppressWarnings(as.numeric(bt$n)) - 2
    ct     <- suppressWarnings(as.numeric(bt$crossing_time))
    ok     <- is.finite(ct)
    if (!any(ok)) next

    # The batch that governs the reported crossing time.
    gov_i  <- which(ok)[which.min(ct[ok])]
    gov_df <- own_df[gov_i]
    if (!is.finite(gov_df) || gov_df >= min_df) next   # nothing wrong here

    sturdy <- is.finite(own_df) & own_df >= min_df
    ct_all <- min(ct[ok])
    ct_fix <- if (any(ok & sturdy)) min(ct[ok & sturdy]) else NA_real_
    if (!.prob_differs(ct_all, ct_fix)) next           # resolution changes nothing

    excl_df <- own_df[!sturdy]
    names(excl_df) <- as.character(bt$batch[!sturdy])

    out[[length(out) + 1]] <- list(
      group           = g,
      governing_batch = as.character(bt$batch[gov_i]),
      governing_n     = as.numeric(bt$n[gov_i]),
      governing_df    = gov_df,
      crossing_all    = ct_all,
      crossing_fixed  = ct_fix,
      excluded        = as.character(bt$batch[!sturdy]),
      excluded_df     = excl_df,
      kept            = as.character(bt$batch[sturdy])
    )
  }
  out
}

# The resolution table: the stability summary rows of the affected groups, with
# crossing_time replaced by the resolved value and the diagnosis appended. The
# value the Stability tab reports is preserved as crossing_time_as_reported so
# the two can be compared side by side.
stability_problem_table <- function(res, problems) {
  if (length(problems) == 0) return(NULL)
  ss <- res$summary
  if (!is.data.frame(ss) || nrow(ss) == 0 || !("analysis_group" %in% names(ss))) {
    return(NULL)
  }

  rows <- lapply(problems, function(p) {
    i <- which(ss$analysis_group == p$group)
    if (length(i) == 0) return(NULL)
    r <- ss[i[1], , drop = FALSE]
    r$crossing_time_as_reported <- p$crossing_all
    r$crossing_time             <- p$crossing_fixed
    r$governing_batch           <- p$governing_batch
    r$governing_batch_n         <- p$governing_n
    r$governing_batch_df        <- p$governing_df
    r$excluded_batches          <- paste(p$excluded, collapse = "; ")
    r
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  out <- do.call(rbind, rows)

  # Lead with the diagnosis, then the rest of the usual stability columns.
  lead <- c("analysis_group", "n_batches", "model_code",
            "crossing_time", "crossing_time_as_reported",
            "governing_batch", "governing_batch_n", "governing_batch_df",
            "excluded_batches")
  lead <- lead[lead %in% names(out)]
  rest <- setdiff(names(out), c(lead, "selected_model"))
  out <- out[, c(lead, rest), drop = FALSE]
  rownames(out) <- NULL
  out
}

# A group's existing plot spec with the thin batches' CONFIDENCE BANDS removed
# while their observations and fitted lines stay on the plot.
#
# Every batch remains visible, so no data is hidden from a diagnostic view; what
# is withheld is exactly what the resolution ignores -- the interval. A thin
# batch's band is the thing that reaches the spec limit at T0, not its data, so
# dropping the band and nothing else is a faithful picture of the resolution.
#
# The band is suppressed by collapsing it onto the fitted line (lower = upper =
# fit), which makes the ribbon zero-width, and the batch is relabelled in the
# legend so a band-less line cannot be misread as a precise one: those batches
# have the WIDEST intervals of all, which is precisely why they are excluded.
#
#   thin_df : named numeric vector, batch label -> its own residual df
stability_problem_plot_spec <- function(spec, thin_df = numeric(0)) {
  if (is.null(spec)) return(NULL)
  s <- spec
  if (!is.data.frame(s$fits) || nrow(s$fits) == 0) return(NULL)

  thin <- names(thin_df)
  if (length(thin) == 0) return(s)

  band_off <- as.character(s$fits$batch) %in% thin
  if (any(band_off)) {
    s$fits$lower[band_off] <- s$fits$fit[band_off]
    s$fits$upper[band_off] <- s$fits$fit[band_off]
  }

  relabel <- function(v) {
    v <- as.character(v)
    hit <- v %in% thin
    if (any(hit)) {
      v[hit] <- paste0(v[hit], "  [band not drawn, df=",
                       formatC(thin_df[v[hit]], format = "g"), "]")
    }
    v
  }
  s$fits$batch <- relabel(s$fits$batch)
  if (is.data.frame(s$points)) s$points$batch <- relabel(s$points$batch)
  s
}

# Render a problem plot: the existing renderer, plus a caption naming the basis.
# The title and subtitle are left exactly as build_stability_plot() makes them.
build_stability_problem_plot <- function(spec, caption = NULL, show_irl = FALSE,
                                         label_limits = TRUE) {
  if (is.null(spec)) return(NULL)
  g <- build_stability_plot(spec, annotate = TRUE, show_irl = show_irl,
                            label_limits = label_limits)
  if (is.null(g) || is.null(caption) || !nzchar(caption)) return(g)
  g +
    ggplot2::labs(caption = caption) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(size = 10, hjust = 0,
                                           colour = "#444444", face = "bold")
    )
}

# Everything the Problems tab needs for one response.
#
# Returns list(
#   n_affected  = <int>,
#   problems    = <list of records>,
#   table       = <data.frame|NULL>,
#   specs       = <named list of filtered plot specs>,
#   captions    = <named character vector, same names as specs>,
#   none_text   = STAB_PROBLEM_NONE
# )
build_stability_problem_report <- function(res, min_df = STAB_PROBLEM_MIN_DF) {
  empty <- list(n_affected = 0L, problems = list(), table = NULL,
                specs = list(), captions = character(0),
                none_text = STAB_PROBLEM_NONE)
  if (!is.list(res)) return(empty)

  problems <- stability_problem_groups(res, min_df = min_df)
  if (length(problems) == 0) return(empty)

  specs <- list()
  caps  <- character(0)
  for (p in problems) {
    spec <- if (is.list(res$plots)) res$plots[[p$group]] else NULL
    s <- stability_problem_plot_spec(spec, p$excluded_df)
    if (is.null(s)) next
    specs[[p$group]] <- s
    # Two short lines: a long single-line caption is clipped at the panel edge.
    caps[p$group] <- paste0(
      "Earliest crossing among batches with residual df >= ", min_df, ": ",
      .prob_fmt_t(p$crossing_fixed),
      "   (Stability tab reports ", .prob_fmt_t(p$crossing_all), ")\n",
      "Bands not drawn for df < ", min_df,
      " batches: the band, not the data, is what reaches the limit at T0."
    )
  }

  list(n_affected = length(problems), problems = problems,
       table = stability_problem_table(res, problems),
       specs = specs, captions = caps, none_text = STAB_PROBLEM_NONE)
}

# Prose for the tab: what was found, why it matters, what the resolution does.
# Returned as plain paragraphs so this file stays free of Shiny.
stability_problem_explanation <- function(report, min_df = STAB_PROBLEM_MIN_DF) {
  if (!is.list(report) || report$n_affected == 0) return(character(0))
  groups <- vapply(report$problems, function(p) p$group, character(1))
  c(
    paste0(
      "What was found: ", report$n_affected, " analysis group(s) -- ",
      paste(groups, collapse = "; "),
      " -- report a crossing time that is governed by a batch whose own ",
      "regression has residual df < ", min_df, "."
    ),
    paste0(
      "Why it matters: for a separate-slope (SSSI) group the crossing time is ",
      "the earliest across batches, each taken from its own individual ",
      "regression. A batch measured at exactly 3 timepoints has residual ",
      "df = 1, where the t-multiplier is 12.71 against 2.78 at df = 4. Its ",
      "confidence band can be several response units wide and already reach a ",
      "spec limit at T0, so the group's crossing time collapses towards 0 on ",
      "almost no information."
    ),
    paste0(
      "The resolution below: the earliest crossing recomputed using only ",
      "batches whose own regression has residual df >= ", min_df,
      " (at least ", min_df + 2, " observations). Nothing is refitted -- each ",
      "batch's own crossing time and band already come from its own ",
      "regression, so this is a filter over the results you have already seen."
    ),
    paste0(
      "How to read the plots: every batch is still shown, with its ",
      "observations and its fitted line, so no data is hidden. What is not ",
      "drawn is the CONFIDENCE BAND of the batches with df < ", min_df,
      ", because that band -- not the data -- is what reaches the spec limit ",
      "at T0 and drives the crossing time to 0. Those batches are marked ",
      "\"[band not drawn, df=...]\" in the legend."
    ),
    paste0(
      "Important: a batch drawn without a band is NOT a precise one. Its ",
      "interval is the widest of all (df = 1 gives a t-multiplier of 12.71 ",
      "against 2.78 at df = 4), which is exactly why its band is unreliable ",
      "for shelf-life purposes and why the resolution leaves it out of the ",
      "earliest-crossing calculation."
    ),
    paste0(
      "Note: the Stability tab, its downloads and the Word memo are unchanged ",
      "and still report the unfiltered crossing time. Use the table below to ",
      "compare the two and decide which basis supports the shelf-life claim."
    )
  )
}
