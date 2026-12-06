# -----------------------------------------------------------------------------
# Stability App - data utilities
#   * read_input_data:        read CSV or Excel
#   * detect_time_column:     first column whose name contains "time" (no case)
#   * detect_batch_column:    first column whose name contains "batch" or "lot"
#   * batch_column_candidates / batch_column_warning: all batch/lot matches,
#                             and the warning shown when there is more than one
#   * remaining_columns:      columns excluding time and batch
#   * make_response_numeric:  coerce response to numeric; text or 0 -> NA
#   * .safe_file:             sanitize a label into a safe file name fragment
#   * response_input_ids:     stable input-id suffix per selected response
#   * batch_unit_keys / drop_small_batch_units: the shared batch-unit
#                             definition and the <3-points drop used by both
#                             analysis engines
#   * small_batches_report / small_groups_report: what the eligibility rules
#                             will drop, for the Data Preview notes
# -----------------------------------------------------------------------------

# Turn an analysis-group label into a filesystem-safe fragment.
.safe_file <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]+", "_", as.character(x))
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) "group" else x
}

read_input_data <- function(file_input) {
  if (is.null(file_input)) {
    stop("No file uploaded.")
  }

  ext <- tolower(tools::file_ext(file_input$name))

  if (ext == "csv") {
    return(read.csv(file_input$datapath, stringsAsFactors = FALSE, check.names = FALSE))
  }

  if (ext %in% c("xls", "xlsx")) {
    return(as.data.frame(readxl::read_excel(file_input$datapath), check.names = FALSE))
  }

  stop("Please upload a CSV or Excel (.xls / .xlsx) file.")
}

# First column whose name contains the keyword (case-insensitive). NULL if none.
detect_first_keyword_column <- function(df, keyword) {
  hits <- which(grepl(keyword, names(df), ignore.case = TRUE))
  if (length(hits) == 0) return(NULL)
  names(df)[hits[1]]
}

# All columns whose name matches any of the patterns (case-insensitive, PCRE),
# in column order. Used where several candidates must be reported, not just
# the one that is used.
detect_keyword_columns <- function(df, keywords) {
  pat  <- paste0("(", paste(keywords, collapse = "|"), ")")
  hits <- which(grepl(pat, names(df), ignore.case = TRUE, perl = TRUE))
  if (length(hits) == 0) return(character(0))
  names(df)[hits]
}

detect_time_column <- function(df) {
  detect_first_keyword_column(df, "time")
}

# The batch (lot) column: the first column whose name contains "batch", or
# "lot" at a word start. Several sites label the same thing either way, so both
# are accepted; when more than one candidate exists the first in column order
# is used and the rest are reported by batch_column_candidates() so the app can
# warn about the choice.
#
# "lot" is anchored with \b because, unlike "batch", it is a substring of words
# that plausibly name other columns -- Pilot, Plot, Slot, Ballot. The anchor is
# a prefix only, so Lot, LOT_ID, "Lot Number" and LotNumber all still match.
BATCH_KEYWORDS <- c("batch", "\\blot")

detect_batch_column <- function(df) {
  cands <- detect_keyword_columns(df, BATCH_KEYWORDS)
  if (length(cands) == 0) return(NULL)
  cands[1]
}

batch_column_candidates <- function(df) {
  detect_keyword_columns(df, BATCH_KEYWORDS)
}

# Warning text when the data holds more than one batch/lot candidate. NULL when
# the choice is unambiguous (0 or 1 candidate).
batch_column_warning <- function(df) {
  cands <- batch_column_candidates(df)
  if (length(cands) < 2) return(NULL)
  paste0(
    "Multiple batch/lot columns found (", paste(cands, collapse = ", "),
    "). Using the first one, \"", cands[1], "\"; the others are treated as ",
    "ordinary columns and remain available as response or factor variables."
  )
}

build_detection_text <- function(time_col, batch_col, batch_candidates = NULL) {
  extra <- if (!is.null(batch_candidates) && length(batch_candidates) > 1) {
    paste0("\nBatch/lot candidates: ", paste(batch_candidates, collapse = ", "),
           " (first one used)")
  } else {
    ""
  }
  paste0(
    "Time column:  ", if (is.null(time_col)) "none detected" else time_col, "\n",
    "Batch column: ", if (is.null(batch_col)) "none detected" else batch_col,
    extra
  )
}

# Columns that remain after excluding time and batch (candidates for response
# and poolability/non-poolability factors).
remaining_columns <- function(df, time_col, batch_col) {
  setdiff(names(df), c(time_col, batch_col))
}

# Coerce a response column to numeric; any text or 0 becomes NA.
make_response_numeric <- function(values) {
  num <- suppressWarnings(as.numeric(as.character(values)))
  num[!is.na(num) & num == 0] <- NA_real_
  num
}

# ---- Number-aware ("natural") ordering --------------------------------------
# Factor levels entered as "number + unit" (e.g. "2.5 mg", "5 mg", "10 mg",
# "15 mg") sort wrong under plain text ordering ("10 mg" < "2.5 mg"). These
# helpers order such labels by the LEADING numeric value when one is present,
# falling back to alphabetical for labels without a leading number. Ties (and
# purely non-numeric labels) break alphabetically. Used for display ordering
# only (tables, group rows) -- never for the statistical fit.
#
# natural_order(x): integer ordering vector for x (like order()).
natural_order <- function(x) {
  x <- as.character(x)
  lead <- sub("^\\s*([-+]?[0-9]*\\.?[0-9]+).*$", "\\1", x)
  num  <- suppressWarnings(as.numeric(lead))
  # Only treat as numeric when the label actually STARTS with a number.
  num[!grepl("^\\s*[-+]?[0-9]*\\.?[0-9]+", x)] <- NA_real_
  order(is.na(num), num, x)
}

# natural_sort(x): the unique values of x in natural order.
natural_sort <- function(x) {
  u <- unique(as.character(x))
  u[natural_order(u)]
}

# natural_rank(x): each element's rank (1..k) among the distinct values of x in
# natural order -- the multi-key building block for do.call(order, ...).
natural_rank <- function(x) match(as.character(x), natural_sort(x))

# natural_order_split(labels, sep): ordering vector for composite labels whose
# components are joined by `sep` (e.g. "25C60RH | 5 mg"), ordering by the first
# component naturally, then the second, and so on -- so each factor within the
# label sorts by its own numeric value.
natural_order_split <- function(labels, sep = " | ") {
  labels <- as.character(labels)
  if (length(labels) == 0) return(integer(0))
  parts <- strsplit(labels, sep, fixed = TRUE)
  k <- max(vapply(parts, length, integer(1)))
  cols <- lapply(seq_len(k), function(j) {
    v <- vapply(parts, function(p) if (length(p) >= j) p[j] else NA_character_,
                character(1))
    natural_rank(v)
  })
  do.call(order, cols)
}

# Apply all type coercions used for display and analysis:
#   * time  -> numeric
#   * batch -> factor
#   * selected factors -> factor
#   * response -> numeric (text / 0 -> NA)
preprocess_data <- function(df, time_col, batch_col, response_col, factor_cols = character(0)) {
  out <- df

  if (!is.null(time_col) && time_col %in% names(out)) {
    out[[time_col]] <- suppressWarnings(as.numeric(as.character(out[[time_col]])))
  }

  if (!is.null(batch_col) && batch_col %in% names(out)) {
    out[[batch_col]] <- as.factor(out[[batch_col]])
  }

  factor_cols <- unique(factor_cols)
  factor_cols <- factor_cols[factor_cols %in% names(out)]
  for (col in factor_cols) {
    out[[col]] <- as.factor(out[[col]])
  }

  # response_col may be a single column or several (multi-response selection);
  # every selected response is coerced in the same pass so one processed frame
  # serves every per-response analysis.
  resp_cols <- response_col[!is.na(response_col) & nzchar(response_col)]
  resp_cols <- unique(resp_cols[resp_cols %in% names(out)])
  for (col in resp_cols) {
    out[[col]] <- make_response_numeric(out[[col]])
  }

  out
}

# Write a named list of data frames to a ZIP of CSVs (one file per element,
# ordered and prefixed 01_, 02_, ... so the order is preserved on disk). Used
# by the per-response and all-response SSSI downloads. An empty list produces
# a ZIP holding a single README so the download is never a broken file.
zip_tables_csv <- function(tables, zipfile, empty_note = "No tables available.") {
  tmpdir <- file.path(tempdir(), paste0("stab_tbl_", as.integer(Sys.time())))
  dir.create(tmpdir, showWarnings = FALSE, recursive = TRUE)
  nms <- names(tables)
  if (is.null(nms)) nms <- rep("", length(tables))
  paths <- character(0)
  for (i in seq_along(tables)) {
    lab <- if (nzchar(nms[i])) nms[i] else paste0("table_", i)
    fn <- file.path(tmpdir, paste0(sprintf("%02d_", i), .safe_file(lab), ".csv"))
    utils::write.csv(tables[[i]], fn, row.names = FALSE, na = "")
    paths <- c(paths, fn)
  }
  if (length(paths) == 0) {
    paths <- file.path(tmpdir, "README.txt")
    writeLines(empty_note, paths)
  }
  utils::zip(zipfile = zipfile, files = paths, flags = "-j9X")
}

# Write a list of plot specs to a ZIP of PNGs via build_stability_plot(). Names
# of the list, when present, become the file names (used to prefix files with
# the response); otherwise each spec's own label is used.
zip_plot_specs <- function(specs, zipfile, show_irl = FALSE,
                           label_limits = TRUE,
                           empty_note = "No plots available.") {
  tmpdir <- file.path(tempdir(), paste0("stab_plots_", as.integer(Sys.time())))
  dir.create(tmpdir, showWarnings = FALSE, recursive = TRUE)
  nms <- names(specs)
  paths <- character(0)
  for (i in seq_along(specs)) {
    lab <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else specs[[i]]$label
    fn <- file.path(tmpdir, paste0(sprintf("%02d_", i), .safe_file(lab), ".png"))
    ggplot2::ggsave(
      fn,
      plot = build_stability_plot(specs[[i]], annotate = TRUE,
                                  show_irl = show_irl,
                                  label_limits = label_limits),
      width = 9, height = 5, dpi = 150
    )
    paths <- c(paths, fn)
  }
  if (length(paths) == 0) {
    paths <- file.path(tmpdir, "README.txt")
    writeLines(empty_note, paths)
  }
  utils::zip(zipfile = zipfile, files = paths, flags = "-j9X")
}

# Stable Shiny input-id suffixes for a set of response names. Ids are derived
# from the response name (not its position) so per-response spec inputs keep
# their values when the selection order changes. Sanitised names that collide
# get a numeric suffix.
response_input_ids <- function(responses) {
  responses <- as.character(responses)
  if (length(responses) == 0) return(setNames(character(0), character(0)))
  ids <- vapply(responses, .safe_file, character(1), USE.NAMES = FALSE)
  dup <- duplicated(ids)
  if (any(dup)) {
    for (i in which(dup)) ids[i] <- paste0(ids[i], "_", i)
  }
  setNames(ids, responses)
}

# Warn about the number of missing values created in the response column.
response_missing_message <- function(df, response_col) {
  if (is.null(response_col) || !nzchar(response_col) || !(response_col %in% names(df))) {
    return(NULL)
  }
  n_missing <- sum(is.na(df[[response_col]]))
  if (n_missing == 0) return(NULL)
  paste0(
    n_missing, " value(s) in response column '", response_col,
    "' are missing (text or 0 set to missing)."
  )
}

# ---- Analysis eligibility rules ---------------------------------------------
# Stated once here and applied by BOTH engines (poolability and stability) so
# the two phases always operate on the same batches:
#   1. a batch unit needs at least STAB_MIN_BATCH_TIMEPOINTS DISTINCT usable
#      timepoints, else it is dropped (too few timepoints to estimate a trend);
#   2. a factor-level combination then needs at least STAB_MIN_BATCH_UNITS
#      batch units, else the whole combination is dropped and not analysed.
# "Batch unit" follows the batch-unit mode: the batch column alone, or the batch
# crossed with the pooled poolability factors ("nested").
#
# Rule 1 counts DISTINCT TIMEPOINTS, not rows. Replicate measurements at the
# same timepoint add rows but no trend information: a unit measured twice at
# each of two timepoints has 4 rows yet only 2 timepoints, and fitting a slope
# through it produces a near-zero residual variance (identical replicates make
# it exactly zero), hence a near-zero slope SE, a p-value close to 0 and a
# collapsed confidence band -- which would then drive the poolability decision
# and the worst-batch choice on essentially no information.
STAB_MIN_BATCH_TIMEPOINTS <- 3
STAB_MIN_BATCH_UNITS      <- 3

# Header of the batch-inventory column that accounts for batches rule 1 removes.
.STAB_EXCL_COL <- paste0("Excluded (<", STAB_MIN_BATCH_TIMEPOINTS,
                         " timepoints)")

# Batch-unit key for each row: the batch column, crossed with the poolable
# factors when batch_unit_mode is "nested" (matching the engines' trend unit).
batch_unit_keys <- function(df, batch_col, poolable = NULL,
                            batch_unit_mode = c("nested", "batch_only")) {
  batch_unit_mode <- match.arg(batch_unit_mode)
  cols <- batch_col
  if (identical(batch_unit_mode, "nested")) {
    cols <- c(batch_col, intersect(poolable, names(df)))
  }
  cols <- cols[cols %in% names(df)]
  if (length(cols) == 0) return(rep(NA_character_, nrow(df)))
  apply(df[, cols, drop = FALSE], 1,
        function(r) paste(as.character(r), collapse = "/"))
}

# Drop batch units with fewer than `min_times` DISTINCT usable timepoints from
# a work frame carrying the batch unit in `unit_col` (factor or character) and
# the time in `time_col`. Shared by both engines so the rule and its wording
# are identical in each. Returns
# list(work = <filtered>, dropped = <character batch-unit labels>).
drop_small_batch_units <- function(work, unit_col = ".batch", time_col = ".tt",
                                   min_times = STAB_MIN_BATCH_TIMEPOINTS) {
  if (nrow(work) == 0) return(list(work = work, dropped = character(0)))
  units <- as.character(work[[unit_col]])
  tvals <- suppressWarnings(as.numeric(as.character(work[[time_col]])))
  n_times <- tapply(tvals, units, function(x) length(unique(x[is.finite(x)])))
  small <- names(n_times)[!is.na(n_times) & n_times < min_times]
  if (length(small) == 0) return(list(work = work, dropped = character(0)))
  work <- work[!(units %in% small), , drop = FALSE]
  if (is.factor(work[[unit_col]])) work[[unit_col]] <- droplevels(work[[unit_col]])
  list(work = work, dropped = small)
}

# Identify batch units with fewer than 3 distinct usable timepoints under the
# configuration -- i.e. the batches that will be dropped from the stability
# analysis. Mirrors the engine: a "cell" is a non-poolable group crossed with the
# batch unit (in "nested" mode the batch is crossed with the poolable factors);
# a row is usable only when response, time and batch are all non-missing.
# Returns a character vector of readable "<batch unit> [n pts]" labels (with the
# group in parentheses when non-poolable factors are present), or empty when
# every batch has at least 3 points.
small_batches_report <- function(df, response_col, time_col, batch_col,
                                 poolable = NULL, nonpoolable = NULL,
                                 batch_unit_mode = c("nested", "batch_only")) {
  batch_unit_mode <- match.arg(batch_unit_mode)
  if (is.null(response_col) || !nzchar(response_col) ||
      !(response_col %in% names(df))) return(character(0))
  if (is.null(time_col)  || !(time_col  %in% names(df))) return(character(0))
  if (is.null(batch_col) || !(batch_col %in% names(df))) return(character(0))

  resp <- make_response_numeric(df[[response_col]])
  tt   <- suppressWarnings(as.numeric(as.character(df[[time_col]])))
  bt   <- df[[batch_col]]
  keep <- !is.na(resp) & !is.na(tt) & !is.na(bt)
  d <- df[keep, , drop = FALSE]
  if (nrow(d) == 0) return(character(0))

  # Non-poolable factors define the group; the batch unit is the batch, crossed
  # with the poolable factors in "nested" mode.
  np <- intersect(nonpoolable, names(d))
  grp <- if (length(np) > 0)
    apply(d[, np, drop = FALSE], 1, function(r) paste(r, collapse = " | ")) else rep("ALL", nrow(d))

  bu_cols <- batch_col
  if (identical(batch_unit_mode, "nested"))
    bu_cols <- c(batch_col, intersect(poolable, names(d)))
  bu <- apply(d[, bu_cols, drop = FALSE], 1, function(r) paste(as.character(r), collapse = "/"))

  # Distinct usable timepoints per (group, batch unit) cell -- the quantity
  # rule 1 tests. Replicates at one timepoint do not help.
  counts <- tapply(tt[keep], list(grp, bu),
                   function(x) length(unique(x[is.finite(x)])))
  out <- character(0)
  for (gi in rownames(counts)) {
    for (ui in colnames(counts)) {
      n <- counts[gi, ui]
      if (!is.na(n) && n < STAB_MIN_BATCH_TIMEPOINTS) {
        lab <- if (identical(gi, "ALL")) ui else paste0(ui, " (group: ", gi, ")")
        out <- c(out, paste0(lab, " [", n, " timepoint(s)]"))
      }
    }
  }
  out
}

# Identify the factor-level combinations that will NOT be analysed because they
# hold fewer than STAB_MIN_BATCH_UNITS batch units once batches with too few
# points are removed. Same cell definition and ordering as
# small_batches_report(), so the two Data Preview notes agree with each other
# and with the engines. Returns readable "<group> [k batch unit(s)]" labels.
small_groups_report <- function(df, response_col, time_col, batch_col,
                                poolable = NULL, nonpoolable = NULL,
                                batch_unit_mode = c("nested", "batch_only")) {
  batch_unit_mode <- match.arg(batch_unit_mode)
  if (is.null(response_col) || !nzchar(response_col) ||
      !(response_col %in% names(df))) return(character(0))
  if (is.null(time_col)  || !(time_col  %in% names(df))) return(character(0))
  if (is.null(batch_col) || !(batch_col %in% names(df))) return(character(0))

  resp <- make_response_numeric(df[[response_col]])
  tt   <- suppressWarnings(as.numeric(as.character(df[[time_col]])))
  bt   <- df[[batch_col]]
  d <- df[!is.na(resp) & !is.na(tt) & !is.na(bt), , drop = FALSE]
  if (nrow(d) == 0) return(character(0))

  np <- intersect(nonpoolable, names(d))
  grp <- if (length(np) > 0)
    apply(d[, np, drop = FALSE], 1, function(r) paste(r, collapse = " | ")) else rep("ALL", nrow(d))
  bu <- batch_unit_keys(d, batch_col, poolable, batch_unit_mode)

  # Distinct timepoints per (group, batch unit); a unit survives only with
  # enough of them, then the group is judged on how many units survive.
  tt_keep <- suppressWarnings(as.numeric(as.character(d[[time_col]])))
  counts <- tapply(tt_keep, list(grp, bu),
                   function(x) length(unique(x[is.finite(x)])))
  out <- character(0)
  for (gi in rownames(counts)) {
    n_units <- sum(!is.na(counts[gi, ]) &
                     counts[gi, ] >= STAB_MIN_BATCH_TIMEPOINTS)
    if (n_units < STAB_MIN_BATCH_UNITS) {
      out <- c(out, paste0(gi, " [", n_units, " batch unit(s)]"))
    }
  }
  out
}

# Batch inventory by factor-level combination and total storage duration --
# the Data Preview equivalent of "Table 1: Summary of number of stability
# batches" in the house shelf-life reports.
#
# One row per factor-level combination (the selected non-poolable factors then
# the poolable ones, in that order), one count column per distinct total
# storage duration, where a batch's duration is the LAST timepoint at which it
# has a usable value for this response. Cells count BATCHES, not observations,
# and an empty cell is shown as "-". A per-row `Total` is appended, a
# `Total (<factor>)` block subtotal when two or more factors are selected
# (subtotalling over the last factor, as the report does for Strength within
# Condition x Package), and a closing `Total` row.
#
# The duration columns count only batches that clear rule 1 (at least
# STAB_MIN_BATCH_TIMEPOINTS distinct timepoints), so it agrees with `n_batches` in
# the stability results. When some batches fall short, a trailing
# `Excluded (<3 pts)` column reports them per combination, so the inventory
# still accounts for every batch in the file.
# Returns NULL when the inputs are not yet selected or no usable rows exist.
batch_duration_summary <- function(df, response_col, time_col, batch_col,
                                   poolable = NULL, nonpoolable = NULL) {
  if (is.null(response_col) || !nzchar(response_col) ||
      !(response_col %in% names(df))) return(NULL)
  if (is.null(time_col)  || !(time_col  %in% names(df))) return(NULL)
  if (is.null(batch_col) || !(batch_col %in% names(df))) return(NULL)

  resp <- make_response_numeric(df[[response_col]])
  tt   <- suppressWarnings(as.numeric(as.character(df[[time_col]])))
  bt   <- as.character(df[[batch_col]])
  ok   <- !is.na(resp) & !is.na(tt) & !is.na(bt)
  if (!any(ok)) return(NULL)

  facs <- unique(c(nonpoolable, poolable))
  facs <- facs[facs %in% names(df)]

  d <- data.frame(.batch = bt[ok], .time = tt[ok], stringsAsFactors = FALSE)
  for (f in facs) d[[f]] <- as.character(df[[f]][ok])

  # Each batch contributes once: its last usable timepoint, plus how many
  # usable points it has (rule 1 decides whether it is counted or excluded).
  by_cols <- c(facs, ".batch")
  keys <- do.call(paste, c(as.list(d[by_cols]), sep = "\r"))
  sp <- split(d$.time, keys)
  per_batch <- data.frame(
    .key    = names(sp),
    .maxt   = vapply(sp, max, numeric(1)),
    .ntimes = vapply(sp, function(x) length(unique(x)), integer(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  per_batch$.eligible <- per_batch$.ntimes >= STAB_MIN_BATCH_TIMEPOINTS

  # Numbers print without a trailing ".0" so "9" stays "9".
  fmt_num <- function(x) {
    ifelse(is.finite(x) & x == round(x), as.character(as.integer(x)),
           as.character(x))
  }
  durs <- sort(unique(per_batch$.maxt[per_batch$.eligible]))
  dur_labels <- fmt_num(durs)

  combo_keys <- if (length(facs) > 0) {
    vapply(strsplit(per_batch$.key, "\r", fixed = TRUE),
           function(p) paste(p[seq_along(facs)], collapse = "\r"), character(1))
  } else {
    rep("All batches", nrow(per_batch))
  }
  # Order the factor-level combinations by each factor's own numeric value where
  # it is "number + unit", not by plain text (so 2.5 mg < 5 mg < 10 mg < 15 mg).
  combos <- unique(combo_keys)
  if (length(facs) > 0 && length(combos) > 1) {
    cm <- do.call(rbind, strsplit(combos, "\r", fixed = TRUE))
    ord <- do.call(order, lapply(seq_len(ncol(cm)), function(j) natural_rank(cm[, j])))
    combos <- combos[ord]
  } else {
    combos <- combos[natural_order(combos)]
  }
  any_excluded <- any(!per_batch$.eligible)

  out <- NULL
  for (ck in combos) {
    idx <- which(combo_keys == ck)
    keep <- idx[per_batch$.eligible[idx]]
    row <- list()
    if (length(facs) > 0) {
      parts <- strsplit(ck, "\r", fixed = TRUE)[[1]]
      for (j in seq_along(facs)) row[[facs[j]]] <- parts[j]
    } else {
      row[["Batches"]] <- "All batches"
    }
    n_tot <- 0L
    for (j in seq_along(durs)) {
      n <- sum(per_batch$.maxt[keep] == durs[j])
      row[[dur_labels[j]]] <- if (n == 0) "-" else as.character(n)
      n_tot <- n_tot + n
    }
    row[["Total"]] <- as.character(n_tot)
    if (any_excluded) {
      n_ex <- length(idx) - length(keep)
      row[[.STAB_EXCL_COL]] <- if (n_ex == 0) "-" else as.character(n_ex)
    }
    out <- rbind(out, as.data.frame(row, stringsAsFactors = FALSE,
                                    check.names = FALSE))
  }

  # Block subtotal over the last factor (e.g. Strength within Condition x
  # Package), printed once per block as in the report.
  if (length(facs) >= 2) {
    blk_cols <- facs[seq_len(length(facs) - 1)]
    blk_key  <- apply(out[, blk_cols, drop = FALSE], 1, paste, collapse = "\r")
    sub_lab  <- paste0("Total (", facs[length(facs) - 1], ")")
    out[[sub_lab]] <- ""
    for (bk in unique(blk_key)) {
      rws <- which(blk_key == bk)
      out[[sub_lab]][rws[1]] <-
        as.character(sum(as.integer(out$Total[rws])))
    }
  }

  # Closing total row: column totals across every combination.
  tot <- out[1, , drop = FALSE]
  tot[1, ] <- ""
  if (length(facs) > 0) tot[[facs[1]]] <- "Total" else tot[["Batches"]] <- "Total"
  sum_cols <- c(dur_labels, "Total", if (any_excluded) .STAB_EXCL_COL)
  for (lab in sum_cols) {
    v <- suppressWarnings(as.integer(out[[lab]]))
    tot[[lab]] <- as.character(sum(v, na.rm = TRUE))
  }
  rbind(out, tot)
}

# Spec-side / limit concordance check (Phase 3 gate).
# Verifies that the provided spec limits agree with the selected spec side
# BEFORE the stability analysis runs. Returns a list with:
#   * error   : character vector of BLOCKING messages (contradictions).
#   * warning : character vector of non-blocking advisories (missing limit).
#
# Rules (per app decision):
#   * "upper"     -> USL is the relevant limit. A provided LSL is a contradiction
#                    (block). A missing USL only warns (run proceeds; crossing
#                    time / internal release limit are left blank).
#   * "lower"     -> LSL is the relevant limit. A provided USL is a contradiction
#                    (block). A missing LSL only warns.
#   * "two.sided" -> no requirement: both sides are allowed and neither is
#                    contradictory; nothing is flagged.
check_spec_concordance <- function(spec_type, lsl, usl) {
  has_val <- function(x) {
    !is.null(x) && length(x) == 1 &&
      is.finite(suppressWarnings(as.numeric(x)))
  }
  has_lsl <- has_val(lsl)
  has_usl <- has_val(usl)
  errs  <- character(0)
  warns <- character(0)

  # Inverted / degenerate spec: when both limits are given, the upper limit must
  # be strictly greater than the lower limit (block regardless of spec side).
  if (has_lsl && has_usl &&
      as.numeric(usl) <= as.numeric(lsl)) {
    errs <- c(errs, paste0(
      "The Upper spec limit (USL = ", as.numeric(usl),
      ") must be greater than the Lower spec limit (LSL = ", as.numeric(lsl),
      "). Correct the limits before running."
    ))
  }

  if (identical(spec_type, "upper")) {
    if (has_lsl) {
      errs <- c(errs, paste(
        "Spec side is 'Upper limit only' but a Lower spec limit (LSL) was",
        "provided. Remove the LSL or change the spec side."
      ))
    }
    if (!has_usl) {
      warns <- c(warns, paste(
        "Spec side is 'Upper limit only' but no Upper spec limit (USL) was",
        "provided; crossing time and internal release limit will be blank."
      ))
    }
  } else if (identical(spec_type, "lower")) {
    if (has_usl) {
      errs <- c(errs, paste(
        "Spec side is 'Lower limit only' but an Upper spec limit (USL) was",
        "provided. Remove the USL or change the spec side."
      ))
    }
    if (!has_lsl) {
      warns <- c(warns, paste(
        "Spec side is 'Lower limit only' but no Lower spec limit (LSL) was",
        "provided; crossing time and internal release limit will be blank."
      ))
    }
  }
  # "two.sided": no requirement -> nothing flagged.

  list(error = errs, warning = warns)
}

# Apply the house display-rounding to a DT table of stability results (item 8).
# Display only -- full precision is preserved in the underlying data.
#   4 dp: alpha, p-values, slope, slope SE, RMSE, slope CI
#   3 dp: z_alpha (fixed multiplier)
#   2 dp: intercept, T0 values, degradation, proposed limits, IRLs
#   1 dp: time columns (shelf life, crossing time)
# Integer counts (n, n_batches, df, order_k) are left unrounded.
apply_stability_rounding <- function(dt, df) {
  g <- function(cols) intersect(cols, names(df))
  d4 <- g(c("alpha", "p_slope", "p_intercept", "slope_p", "slope", "slope_SE",
            "rmse", "slope_CI_lower", "slope_CI_upper"))
  d3 <- g("z_alpha")
  d2 <- g(c("intercept", "value_T0_min", "value_T0_max",
            "value_shelf", "value_shelf_lower", "value_shelf_upper",
            "degradation", "proposed_LSL", "proposed_USL", "LIRL", "UIRL",
            "proposed_LSL_signif", "proposed_USL_signif",
            "LIRL_signif", "UIRL_signif"))
  d1 <- g(c("shelf_life", "crossing_time"))
  if (length(d4)) dt <- DT::formatRound(dt, d4, 4)
  if (length(d3)) dt <- DT::formatRound(dt, d3, 3)
  if (length(d2)) dt <- DT::formatRound(dt, d2, 2)
  if (length(d1)) dt <- DT::formatRound(dt, d1, 1)
  dt
}

# GxP traceability: the R and key package versions used in this session.
# Stamped (versions only) on the Stability summary so any printout or export
# carries the computational environment for the record. All other analysis
# settings are documented in the written statistics memo.
gxp_version_stamp <- function(pkgs = c("shiny", "DT", "lmerTest", "lme4",
                                       "Matrix", "ggplot2", "readxl")) {
  pkg_ver <- function(p) {
    v <- tryCatch(as.character(utils::packageVersion(p)),
                  error = function(e) "not installed")
    paste0(p, " ", v)
  }
  list(
    r        = R.version.string,
    packages = unname(vapply(pkgs, pkg_ver, character(1)))
  )
}

