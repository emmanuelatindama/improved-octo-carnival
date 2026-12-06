# -----------------------------------------------------------------------------
# Stability App - report module: report-model data contract builder
#
# Self-contained, PURE helpers that assemble the "report model": ONE nested
# list describing the BMS stability memo (header / executive summary /
# narrative sections / results table / Table 1 / appendix / references).
#
# Scope of THIS file (step 2):
#   * It only BUILDS DATA. It renders nothing and is NOT wired into ui.R /
#     server.R. Later steps add render_report_docx() (officer + flextable) and
#     render_report_html() that consume this model, plus the Generate Report tab.
#   * The memo's fixed STRUCTURE lives here; the editable PROSE is supplied via
#     the `narrative` argument (built by build_narrative(), a later step) and
#     falls back to visible [placeholders] when absent.
#   * Fields the analyst types (names, dates, drug names) are {{manual}}
#     placeholders; package/condition/dosage/attribute and all statistics are
#     derived from the analysis (see templates/memo_template_spec.md).
#
# Report packages (officer, flextable, pdftools) are checked LAZILY via
# requireNamespace, so sourcing this file never fails if they are missing.
#
# Returned model shape (build_report_model):
#   list(
#     meta              = list(title, department, date, to, performed_by,
#                              verified_by, cc, subject),
#     exec_summary      = list(product_information, requestor_information,
#                              source_data, summary),
#     sections          = list(background, data_handling = list(intro, attributes),
#                              methodology, results = list(intro), conclusion),
#     results_table     = <data.frame|NULL>,   # lean Table 2
#     batch_table       = <data.frame|NULL>,   # Table 1
#     poolability_table = <data.frame|NULL>,   # optional auxiliary
#     appendix          = <data.frame|NULL>,   # raw rows
#     references        = <chr>, paths = <chr>,
#     options           = list(attribute, spec_type, alpha, shelf_life,
#                              n_groups, all_poolable, report_packages)
#   )
#
# Multi-attribute memos (build_multi_report_model) add:
#   attributes = list of per-attribute Results blocks, in report order, each
#     list(attribute, results_intro, attr_conclusion, poolability_table,
#          poolability_no, results_table, results_no, plots, spec_type),
#   plus options$attributes / options$n_attributes. Both renderers loop this
#   slot when present and fall back to the single-attribute layout when absent,
#   so a one-response memo is byte-for-byte the old layout.
# -----------------------------------------------------------------------------

# ---- Lazy report-package availability ---------------------------------------

.RPT_PACKAGES <- c("officer", "flextable", "pdftools")

# Named logical vector: which report packages are installed (lazy, no load).
report_packages_available <- function(pkgs = .RPT_PACKAGES) {
  stats::setNames(vapply(pkgs, requireNamespace, logical(1), quietly = TRUE), pkgs)
}

# Used by the renderers (later steps): stop with a friendly message if any of
# the requested report packages are missing. Never called at source time.
.rpt_require_pkgs <- function(pkgs = .RPT_PACKAGES) {
  ok <- report_packages_available(pkgs)
  if (!all(ok)) {
    miss <- names(ok)[!ok]
    stop("Report feature needs missing package(s): ", paste(miss, collapse = ", "),
         ". Install them, then retry.", call. = FALSE)
  }
  invisible(TRUE)
}

# ---- Small pure helpers (prefixed .rpt_ to avoid clashes) -------------------

# TRUE for NULL / length-0 / NA / empty-or-whitespace string.
.rpt_is_blank <- function(x) {
  if (is.null(x) || length(x) == 0) return(TRUE)
  x1 <- x[[1]]
  if (is.null(x1) || (length(x1) == 1 && is.na(x1))) return(TRUE)
  is.character(x1) && !nzchar(trimws(x1))
}

# First non-blank of a, then b.
.rpt_or <- function(a, b) if (.rpt_is_blank(a)) b else a

# Value if present, else a visible [placeholder] string.
.rpt_ph <- function(x, placeholder) if (.rpt_is_blank(x)) placeholder else as.character(x)[1]

# Coerce to numeric or NA_real_.
.rpt_num <- function(x) if (.rpt_is_blank(x)) NA_real_ else suppressWarnings(as.numeric(x))[1]

# Pull a column from a data.frame, or an NA vector of length n if absent.
.rpt_col <- function(df, name, n) {
  if (is.data.frame(df) && name %in% names(df)) df[[name]] else rep(NA, n)
}

# First column whose name matches any regex pattern (case-insensitive).
.rpt_first_col <- function(df, patterns) {
  if (!is.data.frame(df) || ncol(df) == 0) return(NULL)
  for (p in patterns) {
    hit <- grep(p, names(df), ignore.case = TRUE, value = TRUE)
    if (length(hit) > 0) return(hit[1])
  }
  NULL
}

# Auto-derive a comma-joined value list (e.g., storage conditions) from data.
.rpt_auto_levels <- function(df, patterns, placeholder) {
  col <- .rpt_first_col(df, patterns)
  if (is.null(col)) return(placeholder)
  vals <- unique(df[[col]][!is.na(df[[col]])])
  if (length(vals) == 0) return(placeholder)
  paste(as.character(vals), collapse = ", ")
}

# Map the stability engine's selected_model string -> CSCI / CSSI / SSSI.
# CSCI = Common Slope, Common Intercept;  CSSI = Common Slope, Separate
# Intercepts;  SSSI = Separate Slopes, Separate Intercepts.
.rpt_model_code <- function(selected_model) {
  s <- tolower(as.character(selected_model))
  vapply(s, function(x) {
    if (is.na(x) || !nzchar(x))                        return(NA_character_)
    if (grepl("separate slope", x))                    return("SSSI")
    if (grepl("common slope, *separate intercept", x)) return("CSSI")
    if (grepl("common slope, *common intercept", x))   return("CSCI")
    if (grepl("insufficient|failed", x))               return("N/A")
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# Render a glue-style template against the calling environment. Falls back to a
# minimal {var} substitution when the glue package is unavailable, so narrative
# generation never hard-fails. NOTE: {{...}} appearing in an interpolated VALUE
# (e.g. the support-outcome marker) is preserved as a visible editable marker.
.rpt_glue <- function(template, .envir = parent.frame()) {
  if (requireNamespace("glue", quietly = TRUE)) {
    return(as.character(glue::glue(template, .envir = .envir, .null = "")))
  }
  out  <- template
  toks <- unique(regmatches(template, gregexpr("\\{[^{}]+\\}", template))[[1]])
  for (tok in toks) {
    nm  <- gsub("[{}]", "", tok)
    val <- tryCatch(as.character(get(nm, envir = .envir)), error = function(e) "")
    out <- gsub(tok, val, out, fixed = TRUE)
  }
  out
}

# ---- Table builders ---------------------------------------------------------

# Table 1: one row per batch unit -> storage period (max time) + #timepoints.
# Returns NULL when the column roles are unknown or the data is empty.
.rpt_batch_table <- function(processed_data, batch_col, time_col) {
  if (!is.data.frame(processed_data) || nrow(processed_data) == 0) return(NULL)
  if (.rpt_is_blank(batch_col) || .rpt_is_blank(time_col)) return(NULL)
  if (!all(c(batch_col, time_col) %in% names(processed_data))) return(NULL)

  b <- as.character(processed_data[[batch_col]])
  t <- suppressWarnings(as.numeric(as.character(processed_data[[time_col]])))
  keep <- !is.na(b) & nzchar(b)
  b <- b[keep]; t <- t[keep]
  if (length(b) == 0) return(NULL)

  lots <- natural_sort(b)
  data.frame(
    Lot = lots,
    `Storage period (months)` = vapply(lots, function(L) {
      tt <- t[b == L]; if (all(is.na(tt))) NA_real_ else max(tt, na.rm = TRUE)
    }, numeric(1)),
    `Number of Timepoints` = vapply(lots, function(L) {
      tt <- t[b == L]; length(unique(tt[!is.na(tt)]))
    }, integer(1)),
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
  )
}

# Table 2 (lean): Attribute, Group, Model, Slope, SE, p, RMSE, Spec L/U, plus
# optional CI / proposed-limit / degradation columns. NULL when no results.
.rpt_results_table <- function(stability_summary, attribute, lsl = NA, usl = NA) {
  ss <- stability_summary
  if (!is.data.frame(ss) || nrow(ss) == 0 || "message" %in% names(ss)) return(NULL)
  n <- nrow(ss)
  data.frame(
    Attribute        = rep(.rpt_ph(attribute, "[Attribute]"), n),
    Group            = as.character(.rpt_col(ss, "analysis_group", n)),
    Model            = .rpt_model_code(.rpt_col(ss, "selected_model", n)),
    Slope            = as.numeric(.rpt_col(ss, "slope", n)),
    `Slope SE`       = as.numeric(.rpt_col(ss, "slope_SE", n)),
    `p-value`        = as.numeric(.rpt_col(ss, "slope_p", n)),
    RMSE             = as.numeric(.rpt_col(ss, "rmse", n)),
    `Spec Lower`     = rep(.rpt_num(lsl), n),
    `Spec Upper`     = rep(.rpt_num(usl), n),
    `Slope CI Lower`         = as.numeric(.rpt_col(ss, "slope_CI_lower", n)),
    `Slope CI Upper`         = as.numeric(.rpt_col(ss, "slope_CI_upper", n)),
    `Value at Shelf Life`    = as.numeric(.rpt_col(ss, "value_shelf", n)),
    `95% CI Lower at SL`     = as.numeric(.rpt_col(ss, "value_shelf_lower", n)),
    `95% CI Upper at SL`     = as.numeric(.rpt_col(ss, "value_shelf_upper", n)),
    `Proposed LSL`           = as.numeric(.rpt_col(ss, "proposed_LSL", n)),
    `Proposed USL`           = as.numeric(.rpt_col(ss, "proposed_USL", n)),
    Degradation              = as.numeric(.rpt_col(ss, "degradation", n)),
    `# Batches`      = as.numeric(.rpt_col(ss, "n_batches", n)),
    Alpha            = as.numeric(.rpt_col(ss, "alpha", n)),
    `Worst Batch`    = as.character(.rpt_col(ss, "worst_batch", n)),
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
  )
}

# Poolability display table: one row per (group × factor tested).
# Columns: Attribute, Group, Factor Tested, P-value (Time × Factor, Type 3), Conclusion.
# The Group column is dropped automatically by .rpt_drop_empty_cols() when all
# data are in a single "ALL" group (no non-poolable stratifier).
.rpt_poolability_display_table <- function(pool_tbl, attribute) {
  if (!is.data.frame(pool_tbl) || nrow(pool_tbl) == 0) return(NULL)
  attr_label <- .rpt_ph(attribute, "[Attribute]")
  p_cols <- grep("^p\\(Time x ", names(pool_tbl), value = TRUE)
  p_cols <- p_cols[p_cols != "p(Time x all factors)"]
  if (length(p_cols) == 0) return(NULL)

  rows <- lapply(seq_len(nrow(pool_tbl)), function(i) {
    grp <- as.character(pool_tbl$group[i])
    grp_disp <- if (is.na(grp) || grp == "ALL") "" else grp
    do.call(rbind, lapply(p_cols, function(pcol) {
      pval <- pool_tbl[[pcol]][i]
      factor_name <- sub("^p\\(Time x ", "", sub("\\)$", "", pcol))
      conclusion <- if (is.na(pval)) {
        paste0("Insufficient variation in the data to assess poolability across ",
               factor_name, ".")
      } else if (pval > 0.05) {
        paste0("P-value > 0.05, all ", factor_name, " levels are poolable. ",
               "Data will be combined across ", factor_name, " levels for this attribute.")
      } else {
        paste0("P-value < 0.05, all ", factor_name, " levels are not poolable. ",
               factor_name, " levels will be modelled separately.")
      }
      data.frame(
        Attribute                         = attr_label,
        Group                             = grp_disp,
        `Factor Tested`                   = factor_name,
        `P-value (Time × Factor, Type 3)` = pval,
        Conclusion                        = conclusion,
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    }))
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

# ---- Main entry: assemble the single report model ---------------------------

# All arguments are optional / may be NULL; the function always returns a
# complete skeleton with [placeholders] so it can drive a preview even before
# an analysis has run.
#
#   stability_summary   : stability_state()$data$summary  (one row per group)
#   poolability_summary : poolability_state()$data$summary (optional)
#   narrative           : named list of editable prose (build_narrative(); opt.)
#   metadata            : named list of manual header/product fields + column
#                         roles (time_col, batch_col, response/attribute,
#                         spec_type, lsl, usl, data_path, analysis_path,
#                         spec_source, shelf_life)
#   processed_data      : cleaned long-format data (Table 1 + appendix)
build_report_model <- function(stability_summary = NULL,
                               poolability_summary = NULL,
                               narrative = NULL,
                               metadata = NULL,
                               processed_data = NULL,
                               plots = NULL) {

  meta <- if (is.list(metadata))  metadata  else list()
  nar  <- if (is.list(narrative)) narrative else list()

  # Column roles + run-level facts (passed by the app; all optional).
  time_col  <- meta$time_col
  batch_col <- meta$batch_col
  attribute <- .rpt_or(meta$response, meta$attribute)
  spec_type <- .rpt_or(meta$spec_type, "two.sided")

  has_ss     <- is.data.frame(stability_summary) && nrow(stability_summary) > 0 &&
                !("message" %in% names(stability_summary))
  alpha_disp <- if (has_ss && "alpha"      %in% names(stability_summary))
                  stability_summary$alpha[1]      else NA_real_
  shelf_life <- if (has_ss && "shelf_life" %in% names(stability_summary))
                  stability_summary$shelf_life[1] else .rpt_num(meta$shelf_life)

  # ---- Memo header / title block -------------------------------------------
  meta_block <- list(
    title        = "Memorandum",
    department   = c("Global Product Development & Supply", "Global Statistics"),
    date         = .rpt_ph(meta$date,         format(Sys.Date(), "%B %d, %Y")),
    to           = .rpt_ph(meta$to,           "[Requestor]"),
    performed_by = .rpt_ph(meta$performed_by, "[Performed By]"),
    verified_by  = .rpt_ph(meta$verified_by,  "[Verified By]"),
    cc           = .rpt_ph(meta$cc,           "Nagle, Padraic"),
    subject      = .rpt_ph(meta$subject,
                           "GPS MST Statistics Memo [Year] [Product] [Number] [Purpose]")
  )

  # ---- Executive summary ----------------------------------------------------
  n_lots <- if (!.rpt_is_blank(batch_col) && is.data.frame(processed_data) &&
                batch_col %in% names(processed_data)) {
    length(unique(processed_data[[batch_col]][!is.na(processed_data[[batch_col]])]))
  } else NA_integer_

  data_age <- if (!.rpt_is_blank(time_col) && is.data.frame(processed_data) &&
                  time_col %in% names(processed_data)) {
    tt <- suppressWarnings(as.numeric(as.character(processed_data[[time_col]])))
    if (all(is.na(tt))) "[Age of Data]" else paste(max(tt, na.rm = TRUE), "months")
  } else "[Age of Data]"

  exec <- list(
    product_information = list(
      generic_name      = .rpt_ph(meta$generic_name, "[Generic Name]"),
      trade_name        = .rpt_ph(meta$trade_name,   "[Trade Name]"),
      ds_or_dp          = .rpt_ph(meta$ds_or_dp,     "[Drug Substance / Drug Product]"),
      market            = .rpt_ph(meta$market,       "[Applicable Market]"),
      storage_condition = .rpt_ph(meta$storage_condition,
                            .rpt_auto_levels(processed_data, c("condition", "storage"),
                                             "[Storage Condition]")),
      package_strength  = .rpt_ph(meta$package_strength,
                            .rpt_auto_levels(processed_data,
                                             c("packag", "strength", "dosage", "container"),
                                             "[Package / Strength]"))
    ),
    requestor_information = list(
      request_site = .rpt_ph(meta$request_site, "[Request Site]"),
      purpose      = .rpt_ph(.rpt_or(nar$purpose, meta$purpose), "[Purpose of Request]")
    ),
    source_data = list(
      data_type        = .rpt_ph(meta$data_type, "Stability data"),
      data_age         = data_age,
      n_stability_lots = if (is.na(n_lots)) "[# Stability Lots]" else as.character(n_lots),
      n_release_lots   = .rpt_ph(meta$n_release_lots, "N/A")
    ),
    summary = .rpt_ph(.rpt_or(nar$summary, nar$recommendation),
                      "[Summary statement of the finding.]")
  )

  # ---- Narrative sections (structure here, prose from `narrative`) ----------
  attrs_vec <- if (!.rpt_is_blank(attribute)) attribute else NULL

  sections <- list(
    background = .rpt_ph(nar$background,
                  "[Background: which team requested the analysis and why.]"),
    data_handling = list(
      intro = .rpt_ph(nar$data_handling_intro,
                "Table 1 summarizes the batches included in the stability analysis."),
      attributes = attrs_vec
    ),
    methodology = .rpt_ph(nar$methodology,
                  paste0("[Methodology: ANCOVA per STA-SOP-001; poolability ",
                         "significance levels per the ICH Q1E extension ",
                         "(Dong et al.); CSCI/CSSI/SSSI model selection.]")),
    results = list(
      intro = .rpt_ph(nar$results_intro,
                "Table 2 summarizes poolability assessment results. Table 3 summarizes the results of the stability analysis.")
    ),
    conclusion = .rpt_ph(nar$conclusion,
                  "[Conclusion: supports / does not support the proposed shelf-life.]")
  )

  # ---- Tables ---------------------------------------------------------------
  results_table <- .rpt_results_table(stability_summary, attribute,
                                      lsl = meta$lsl, usl = meta$usl)
  batch_table   <- .rpt_batch_table(processed_data, batch_col, time_col)
  pool_tbl      <- if (is.data.frame(poolability_summary) &&
                       nrow(poolability_summary) > 0 &&
                       !("message" %in% names(poolability_summary)))
                     poolability_summary else NULL
  appendix      <- if (is.data.frame(processed_data) && nrow(processed_data) > 0)
                     processed_data else NULL

  # Overall poolability flag (NA if any group is indeterminate).
  all_poolable <- NA
  if (is.data.frame(pool_tbl) && "poolable" %in% names(pool_tbl)) {
    pv <- as.logical(pool_tbl$poolable)
    all_poolable <- if (all(!is.na(pv))) all(pv) else NA
  }

  # ---- References + source paths -------------------------------------------
  references <- c(
    "ICH Q1E Evaluation for Stability Data, Step 4 (2003)",
    "STA-SOP-001 Statistical Analysis of Stability Data v06",
    "STA-SOP-028 Setting Statistically based Shelf-Life Specification Limits",
    paste0("Dong et al. Extensions to the ICH Q1E Approach for the Statistical ",
           "Evaluation of Stability Data for a Large Number of Lots, ",
           "Journal of Pharmaceutical Innovation (2018) 13:69-76.")
  )
  paths <- c(
    if (!.rpt_is_blank(meta$data_path))     paste0("Data: ",        meta$data_path),
    if (!.rpt_is_blank(meta$analysis_path)) paste0("Analysis: ",    meta$analysis_path),
    if (!.rpt_is_blank(meta$spec_source))   paste0("Spec limits: ", meta$spec_source)
  )

  # ---- Assemble the single report-model list -------------------------------
  list(
    meta              = meta_block,
    exec_summary      = exec,
    sections          = sections,
    results_table     = results_table,
    batch_table       = batch_table,
    poolability_table = pool_tbl,
    appendix          = appendix,
    plots             = if (is.list(plots) && length(plots) > 0) plots else NULL,
    references        = references,
    paths             = paths,
    options = list(
      attribute       = if (.rpt_is_blank(attribute)) NA_character_ else as.character(attribute)[1],
      spec_type       = spec_type,
      alpha           = alpha_disp,
      shelf_life      = shelf_life,
      n_groups        = if (is.data.frame(results_table)) nrow(results_table) else 0L,
      all_poolable    = all_poolable,
      report_packages = report_packages_available()
    )
  )
}

# ---- Editable narrative (glue templates) ------------------------------------

# build_narrative(): returns the memo's editable prose fields, generated from
# glue templates aligned to ICH Q1A(R2)/Q1E and the stability decision logic
# (shelf life, model-selection / poolability outcome, proposed limits). Fields
# lacking data render visible [placeholders]. The support / no-support outcome
# is left as an explicit {{supports / does not support}} marker because the
# earliest-crossing time is added manually (per the template spec). Pure: no
# side effects, no app wiring. Returned names match the keys build_report_model
# consumes via its `narrative` argument.
build_narrative <- function(stability_summary = NULL, metadata = NULL,
                            pool_table_no = 2, stab_table_no = 3) {
  meta <- if (is.list(metadata)) metadata else list()
  # Table numbers are parameters because a multi-attribute memo numbers its
  # tables sequentially across the per-attribute Results sections.
  pool_table_no <- as.character(pool_table_no)
  stab_table_no <- as.character(stab_table_no)

  # ---- Facts (auto where available, else visible placeholders) -------------
  attribute  <- .rpt_ph(.rpt_or(meta$response, meta$attribute), "[Attribute]")
  product    <- .rpt_ph(.rpt_or(meta$trade_name, meta$generic_name), "[Product]")
  team       <- .rpt_ph(meta$requesting_team, "[Requesting Team]")
  markets    <- .rpt_ph(meta$market, "[Markets]")
  conditions <- .rpt_ph(meta$storage_condition, "[Storage Condition(s)]")
  submission <- .rpt_ph(meta$submission, "regulatory submission")
  data_type  <- tolower(.rpt_ph(meta$data_type, "stability data"))

  # Shelf life N (prefer the analysis value; integer when whole).
  sl  <- if (is.data.frame(stability_summary) && nrow(stability_summary) > 0 &&
             "shelf_life" %in% names(stability_summary)) stability_summary$shelf_life[1]
         else .rpt_num(meta$shelf_life)
  N <- if (is.na(.rpt_num(sl))) "[N]" else {
    sln <- .rpt_num(sl)
    if (sln == round(sln)) as.character(as.integer(sln)) else as.character(sln)
  }

  # Support outcome is NOT computed (earliest-crossing time is manual): keep an
  # explicit editable choice unless the caller supplies one.
  support_choice <- .rpt_ph(meta$support, "{{supports / does not support}}")

  # Model-selection / poolability outcome (CSCI/CSSI/SSSI actually chosen).
  models_phrase <- "the appropriate CSCI, CSSI, or SSSI model was selected for each analysis group"
  if (is.data.frame(stability_summary) && "selected_model" %in% names(stability_summary)) {
    codes <- unique(stats::na.omit(.rpt_model_code(stability_summary$selected_model)))
    codes <- codes[codes %in% c("CSCI", "CSSI", "SSSI")]
    if (length(codes) == 1) {
      models_phrase <- paste0("a ", codes, " model was selected")
    } else if (length(codes) > 1) {
      models_phrase <- paste0("a combination of ", paste(codes, collapse = ", "),
                              " models was selected across analysis groups")
    }
  }

  # Proposed limits present?
  prop_cols <- intersect(c("proposed_LSL", "proposed_USL"), names(stability_summary))
  has_proposed <- is.data.frame(stability_summary) && length(prop_cols) > 0 &&
    any(is.finite(suppressWarnings(as.numeric(unlist(stability_summary[prop_cols])))))
  proposed_sentence <- if (isTRUE(has_proposed))
    paste0(" Proposed limits for the shelf life are provided in Table ",
           stab_table_no, ".") else ""

  # ---- glue templates (single-line via paste0; ICH-aligned, trimmed) -------
  recommendation <- .rpt_glue(paste0(
    "Stability analysis was performed for {attribute} of {product}. The analysis {support_choice} ",
    "a {N}-month shelf-life at the {conditions} storage condition."))

  summary_txt <- .rpt_glue(paste0(
    "A statistical analysis was conducted to assess the stability profile of {product} at the ",
    "{conditions} storage condition in order to support a {N}-month shelf-life. The analysis ",
    "{support_choice} the proposed {N}-month shelf-life."))

  purpose_default <- .rpt_glue("Shelf-life assessment ({N}-month projection)")
  purpose <- .rpt_ph(meta$purpose, purpose_default)

  background <- .rpt_glue(paste0(
    "The {team} requested a statistical analysis to assess the stability profile of {product} at ",
    "the {conditions} storage condition. The purpose of this analysis is to provide statistical ",
    "support for {submission} in {markets}."))

  data_handling_intro <- .rpt_glue(paste0(
    "Table 1 summarizes the batches included in the stability analysis. The quality attribute(s) ",
    "evaluated: {attribute}. All data used in this analysis are provided in the Appendix."))

  methodology <- .rpt_glue(paste0(
    "The stability data summarized in Table 1 were analyzed using analysis of covariance (ANCOVA) ",
    "for each quality attribute in accordance with STA-SOP-001 (Statistical Analysis of Stability ",
    "Data) and ICH Q1A(R2)/Q1E. A full-factorial model including intercept, batch, time, and the ",
    "batch-by-time interaction was fitted and then reduced by removing nonsignificant terms, with ",
    "the poolability p-values evaluated against significance levels based on the ICH guideline ",
    "extension (Dong et al., 2018) for the number of batches analyzed. Batch slopes were assessed ",
    "first; if slopes were common, intercept differences (batch effect) were then tested. Based on ",
    "these tests, one of the following models was selected: CSCI (Common Slope, Common Intercept; ",
    "fully pooled), CSSI (Common Slope, Separate Intercepts), or SSSI (Separate Slopes, Separate ",
    "Intercepts; no pooling). When the slope term was not statistically significant (p > 0.05), ",
    "indicating nearly steady attribute levels over time, the slope and its standard error were ",
    "treated as zero, consistent with ICH Q1E and STA-SOP-001."))

  results_intro <- .rpt_glue(paste0(
    "Table {pool_table_no} summarizes poolability assessment results. Table {stab_table_no} ",
    "summarizes the results of the stability analysis for {attribute} of {product}; ",
    "{models_phrase}. The final selected model, parameter estimates, and RMSE are ",
    "reported.{proposed_sentence}"))

  conclusion <- .rpt_glue(paste0(
    "The stability analysis {support_choice} a {N}-month shelf-life for {product}. This conclusion ",
    "assumes that the available batches are representative of routine production and that the ",
    "stability profile remains consistent."))

  # Attribute-level closing sentence, used at the end of each per-attribute
  # Results section of a multi-attribute memo.
  attr_conclusion <- .rpt_glue(paste0(
    "For {attribute}, the analysis {support_choice} the proposed {N}-month shelf-life at the ",
    "{conditions} storage condition."))

  list(
    recommendation      = recommendation,
    summary             = summary_txt,
    purpose             = purpose,
    background          = background,
    data_handling_intro = data_handling_intro,
    methodology         = methodology,
    results_intro       = results_intro,
    attr_conclusion     = attr_conclusion,
    conclusion          = conclusion
  )
}

# ---- Multi-attribute report model -------------------------------------------

# build_multi_report_model(): one memo covering several quality attributes.
# The memo-level content (header, executive summary, background, data handling,
# methodology, references, appendix) is shared; the Results block repeats per
# attribute, and tables are numbered sequentially across those blocks (Table 1
# is always the batch summary).
#
#   attributes : list of per-attribute inputs, in report order. Each element:
#                list(attribute            = <response name>,
#                     stability_summary    = <summary data frame>,
#                     poolability_summary  = <optional data frame>,
#                     plots                = <optional list of plot specs>,
#                     narrative            = <optional list(results_intro=,
#                                             attr_conclusion=)>,
#                     lsl =, usl =, spec_type =)
#   narrative / metadata / processed_data : as build_report_model(); metadata
#                should carry every attribute (e.g. comma-joined) so the shared
#                prose names them all.
build_multi_report_model <- function(attributes = list(),
                                     narrative = NULL,
                                     metadata = NULL,
                                     processed_data = NULL) {
  attributes <- attributes[!vapply(attributes, is.null, logical(1))]
  meta <- if (is.list(metadata)) metadata else list()

  # Shared skeleton: built from the first attribute so every memo-level field
  # (exec summary, batch table, appendix, references) is produced by exactly
  # the same code as a single-attribute memo.
  first <- if (length(attributes) > 0) attributes[[1]] else list()
  base_meta <- meta
  if (!.rpt_is_blank(first$attribute) && .rpt_is_blank(meta$attribute)) {
    base_meta$attribute <- first$attribute
  }
  model <- build_report_model(
    stability_summary   = first$stability_summary,
    poolability_summary = first$poolability_summary,
    narrative           = narrative,
    metadata            = base_meta,
    processed_data      = processed_data,
    plots               = first$plots
  )

  # Per-attribute Results blocks with sequential table numbers. A poolability
  # table is only numbered when that attribute actually has one.
  table_no <- 1L   # Table 1 = batch summary
  blocks <- lapply(attributes, function(a) {
    attr_name <- .rpt_ph(a$attribute, "[Attribute]")
    pool_tbl <- if (is.data.frame(a$poolability_summary) &&
                    nrow(a$poolability_summary) > 0 &&
                    !("message" %in% names(a$poolability_summary)))
                  a$poolability_summary else NULL
    pool_disp <- .rpt_poolability_display_table(pool_tbl, attr_name)
    pool_no <- if (is.data.frame(pool_disp)) {
      table_no <<- table_no + 1L
      table_no
    } else NA_integer_
    table_no <<- table_no + 1L
    stab_no <- table_no

    nar <- if (is.list(a$narrative)) a$narrative else list()
    gen <- tryCatch(
      build_narrative(
        a$stability_summary,
        utils::modifyList(meta, list(response = a$attribute,
                                     attribute = a$attribute)),
        pool_table_no = if (is.na(pool_no)) stab_no else pool_no,
        stab_table_no = stab_no
      ),
      error = function(e) list()
    )

    list(
      attribute       = attr_name,
      results_intro   = .rpt_or(nar$results_intro,   gen$results_intro),
      attr_conclusion = .rpt_or(nar$attr_conclusion, gen$attr_conclusion),
      poolability_table = pool_tbl,
      poolability_no    = pool_no,
      results_table   = .rpt_results_table(a$stability_summary, attr_name,
                                           lsl = a$lsl, usl = a$usl),
      results_no      = stab_no,
      plots           = if (is.list(a$plots) && length(a$plots) > 0) a$plots else NULL,
      spec_type       = .rpt_or(a$spec_type, "two.sided")
    )
  })

  model$attributes <- blocks
  model$options$attributes <- vapply(blocks, function(b) as.character(b$attribute),
                                     character(1))
  model$options$n_attributes <- length(blocks)
  model
}

# ---- Word renderer (officer + flextable) ------------------------------------

# Memo fonts: Times New Roman body (the BMS stability-memo default) with Arial
# for the masthead title and section headings.
.RPT_FONT      <- "Times New Roman"
.RPT_FONT_HEAD <- "Arial"

# Coerce any value to a single display string (NA/blank -> "").
.rpt_chr <- function(x) if (.rpt_is_blank(x)) "" else as.character(x)[1]

# A formatted text run in the memo font.
.rpt_ft <- function(text, size = 11, bold = FALSE, color = "#000000", italic = FALSE,
                    font = .RPT_FONT) {
  officer::ftext(.rpt_chr(text),
                 officer::fp_text(font.family = font, font.size = size,
                                  bold = bold, italic = italic, color = color))
}

# A single-run paragraph (fpar) with alignment + bottom spacing.
.rpt_par_text <- function(text, size = 11, bold = FALSE, color = "#000000",
                          align = "left", italic = FALSE, space_after = 6,
                          font = .RPT_FONT) {
  officer::fpar(.rpt_ft(text, size, bold, color, italic, font = font),
                fp_p = officer::fp_par(text.align = align,
                                       padding.top = 0, padding.bottom = space_after))
}

# Display-format a data.frame: round numerics (4 sig digits), NA -> "".
.rpt_display_df <- function(df, digits = 4) {
  as.data.frame(lapply(df, function(col) {
    if (is.numeric(col)) {
      out <- formatC(col, format = "g", digits = digits)
      out <- trimws(out)
      out[is.na(col)] <- ""
      out
    } else {
      out <- as.character(col); out[is.na(out)] <- ""; out
    }
  }), check.names = FALSE, stringsAsFactors = FALSE)
}

# Drop columns that are entirely empty (operates on a display/character df).
.rpt_drop_empty_cols <- function(df) {
  keep <- vapply(df, function(col) any(nzchar(col)), logical(1))
  if (!any(keep)) return(df)
  df[, keep, drop = FALSE]
}

# A bordered data table flextable fitted to the page width.
.rpt_table_ft <- function(df, size = 9, header_fill = "#D9D9D9") {
  ft <- flextable::flextable(df)
  ft <- flextable::theme_box(ft)
  ft <- flextable::font(ft, fontname = .RPT_FONT, part = "all")
  ft <- flextable::fontsize(ft, size = size, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::bg(ft, bg = header_fill, part = "header")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::valign(ft, valign = "center", part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}

# A borderless 2-column table (memo header rows: bold label | value).
.rpt_borderless_ft <- function(df) {
  ft <- flextable::flextable(df)
  ft <- flextable::delete_part(ft, part = "header")
  ft <- flextable::border_remove(ft)
  ft <- flextable::font(ft, fontname = .RPT_FONT, part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all")
  ft <- flextable::bold(ft, j = 1, part = "body")
  ft <- flextable::align(ft, align = "left", part = "all")
  ft <- flextable::valign(ft, valign = "top", part = "all")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}

# The Executive Summary table: grey section-header rows (merged) + label/value.
.rpt_exec_ft <- function(exec) {
  pinfo <- exec$product_information
  rinfo <- exec$requestor_information
  sdata <- exec$source_data
  rows <- list(
    list("Product Information", NA),
    list("Generic Name", pinfo$generic_name),
    list("Trade Name", pinfo$trade_name),
    list("Drug Substance / Drug Product", pinfo$ds_or_dp),
    list("Applicable Market", pinfo$market),
    list("Applicable Storage Condition", pinfo$storage_condition),
    list("Applicable Package/Strength", pinfo$package_strength),
    list("Requestor Information", NA),
    list("Request Site", rinfo$request_site),
    list("Purpose of Request", rinfo$purpose),
    list("Source Data", NA),
    list("Type(s) of Data", sdata$data_type),
    list("Age of Stability Data", sdata$data_age),
    list("# Stability Lots", sdata$n_stability_lots),
    list("# Release Lots", sdata$n_release_lots),
    list("Summary", exec$summary)
  )
  is_hdr <- vapply(rows, function(r) length(r[[2]]) == 1 && is.na(r[[2]]), logical(1))
  labels <- vapply(rows, function(r) as.character(r[[1]]), character(1))
  values <- vapply(rows, function(r)
    if (length(r[[2]]) == 1 && is.na(r[[2]])) "" else .rpt_chr(r[[2]]), character(1))
  df <- data.frame(Label = labels, Value = values, check.names = FALSE, stringsAsFactors = FALSE)
  hdr_idx <- which(is_hdr); non_idx <- which(!is_hdr)
  thin <- officer::fp_border(color = "black", width = 0.5)

  ft <- flextable::flextable(df)
  ft <- flextable::delete_part(ft, part = "header")
  ft <- flextable::border_remove(ft)
  ft <- flextable::border_outer(ft, part = "body", border = thin)
  ft <- flextable::border_inner_h(ft, part = "body", border = thin)
  ft <- flextable::border_inner_v(ft, part = "body", border = thin)
  ft <- flextable::font(ft, fontname = .RPT_FONT, part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all")
  for (i in hdr_idx) ft <- flextable::merge_at(ft, i = i, j = 1:2, part = "body")
  ft <- flextable::bg(ft, i = hdr_idx, bg = "#D9D9D9", part = "body")
  ft <- flextable::bold(ft, i = hdr_idx, part = "body")
  ft <- flextable::bg(ft, i = non_idx, j = 1, bg = "#D9D9D9", part = "body")
  ft <- flextable::bold(ft, i = non_idx, j = 1, part = "body")
  ft <- flextable::align(ft, align = "left", part = "body")
  ft <- flextable::valign(ft, valign = "center", part = "body")
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}

# render_report_docx(): write the report model to a BMS-style Word memo.
# Pure: writes to `file` and returns the path invisibly. Requires officer +
# flextable (checked lazily). Portrait body + landscape appendix; a
# "Page X of Y" footer on every page (Times New Roman body, Arial headings).
render_report_docx <- function(report_model, file) {
  .rpt_require_pkgs(c("officer", "flextable"))
  m <- report_model
  if (!is.list(m)) stop("report_model must be a list (from build_report_model()).")

  thin <- officer::fp_border(color = "black", width = 0.5)
  foot_prop <- officer::fp_text(font.family = .RPT_FONT, font.size = 9, color = "#666666")

  footer_block <- officer::block_list(officer::fpar(
    officer::ftext("Page ", foot_prop), officer::run_word_field("PAGE", prop = foot_prop),
    officer::ftext(" of ", foot_prop), officer::run_word_field("NUMPAGES", prop = foot_prop),
    fp_p = officer::fp_par(text.align = "center")))

  ps_portrait <- officer::prop_section(
    page_size = officer::page_size(orient = "portrait"),
    page_margins = officer::page_mar(), type = "nextPage",
    footer_default = footer_block)
  ps_landscape <- officer::prop_section(
    page_size = officer::page_size(orient = "landscape"),
    page_margins = officer::page_mar(), type = "nextPage",
    footer_default = footer_block)

  doc <- officer::read_docx()

  # ---- Memo header ---------------------------------------------------------
  doc <- officer::body_add_fpar(doc, officer::fpar(.rpt_ft("Memorandum", 16, TRUE, font = .RPT_FONT_HEAD),
           fp_p = officer::fp_par(text.align = "center", padding.bottom = 4,
                                  border.bottom = officer::fp_border(color = "black", width = 1))))
  doc <- officer::body_add_fpar(doc,
           .rpt_par_text("Global Product Development & Supply", 12, TRUE, align = "center",
                         space_after = 2, font = .RPT_FONT_HEAD))
  doc <- officer::body_add_fpar(doc,
           .rpt_par_text("Global Statistics", 12, TRUE, align = "center",
                         space_after = 8, font = .RPT_FONT_HEAD))

  mh <- m$meta
  meta_df <- data.frame(
    L = c("DATE:", "TO:", "PERFORMED BY:", "VERIFIED BY:", "CC:", "SUBJECT:"),
    R = c(.rpt_chr(mh$date), .rpt_chr(mh$to), .rpt_chr(mh$performed_by),
          .rpt_chr(mh$verified_by), .rpt_chr(mh$cc), .rpt_chr(mh$subject)),
    check.names = FALSE, stringsAsFactors = FALSE)
  doc <- flextable::body_add_flextable(doc, .rpt_borderless_ft(meta_df), align = "left")
  doc <- officer::body_add_par(doc, "")

  # ---- Executive Summary ---------------------------------------------------
  doc <- officer::body_add_fpar(doc, officer::fpar(.rpt_ft("Executive Summary", 11, TRUE, font = .RPT_FONT_HEAD),
           fp_p = officer::fp_par(text.align = "center", padding = 3,
                                  border.top = thin, border.bottom = thin,
                                  border.left = thin, border.right = thin)))
  doc <- flextable::body_add_flextable(doc, .rpt_exec_ft(m$exec_summary))
  doc <- officer::body_add_par(doc, "")

  # ---- Sections ------------------------------------------------------------
  s <- m$sections
  doc <- officer::body_add_fpar(doc, .rpt_par_text("Background", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
  doc <- officer::body_add_fpar(doc, .rpt_par_text(s$background, 11))

  doc <- officer::body_add_fpar(doc, .rpt_par_text("Data Handling", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
  doc <- officer::body_add_fpar(doc, .rpt_par_text(s$data_handling$intro, 11))
  doc <- officer::body_add_fpar(doc,
           .rpt_par_text("Table 1: Summary of batches included in the stability analysis.",
                         11, TRUE, space_after = 2))
  if (is.data.frame(m$batch_table)) {
    doc <- flextable::body_add_flextable(doc, .rpt_table_ft(.rpt_display_df(m$batch_table), size = 9))
  } else {
    doc <- officer::body_add_fpar(doc,
             .rpt_par_text("Batch summary not available.", 10, italic = TRUE, color = "#777777"))
  }
  doc <- officer::body_add_par(doc, "")

  doc <- officer::body_add_fpar(doc, .rpt_par_text("Methodology", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
  doc <- officer::body_add_fpar(doc, .rpt_par_text(s$methodology, 11))

  doc <- officer::body_add_fpar(doc, .rpt_par_text("Results", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))

  # One Results block per attribute. A single-attribute memo is the one-element
  # case of the same loop: build_report_model() output is wrapped into one
  # block carrying the classic Table 2 / Table 3 numbering.
  blocks <- if (is.list(m$attributes) && length(m$attributes) > 0) {
    m$attributes
  } else {
    pool_disp0 <- .rpt_poolability_display_table(m$poolability_table,
                                                 m$options$attribute)
    list(list(
      attribute         = m$options$attribute,
      results_intro     = s$results$intro,
      attr_conclusion   = NULL,
      poolability_table = m$poolability_table,
      poolability_no    = if (is.data.frame(pool_disp0)) 2L else NA_integer_,
      results_table     = m$results_table,
      results_no        = if (is.data.frame(pool_disp0)) 3L else 2L,
      plots             = m$plots
    ))
  }
  multi <- length(blocks) > 1

  for (b in blocks) {
    if (multi) {
      doc <- officer::body_add_fpar(doc, .rpt_par_text(
        paste0("Results — ", .rpt_chr(b$attribute)), 11, TRUE,
        space_after = 3, font = .RPT_FONT_HEAD))
    }
    doc <- officer::body_add_fpar(doc, .rpt_par_text(b$results_intro, 11))

    # Poolability table for this attribute (omitted when poolability not run).
    pool_disp <- .rpt_poolability_display_table(b$poolability_table, b$attribute)
    if (is.data.frame(pool_disp)) {
      doc <- officer::body_add_fpar(doc, .rpt_par_text(
        paste0("Table ", b$poolability_no, ": Poolability assessment results",
               if (multi) paste0(" for ", .rpt_chr(b$attribute)) else "", "."),
        11, TRUE, space_after = 2))
      doc <- flextable::body_add_flextable(doc,
               .rpt_table_ft(.rpt_drop_empty_cols(.rpt_display_df(pool_disp)), size = 9))
      doc <- officer::body_add_par(doc, "")
    }

    # Stability results table for this attribute.
    doc <- officer::body_add_fpar(doc, .rpt_par_text(
      paste0("Table ", b$results_no, ": Summary of stability analysis results",
             if (multi) paste0(" for ", .rpt_chr(b$attribute)) else "", "."),
      11, TRUE, space_after = 2))
    if (is.data.frame(b$results_table)) {
      memo_cols <- intersect(
        c("Attribute", "Group", "Model", "Slope", "Slope SE", "p-value", "RMSE",
          "Spec Lower", "Spec Upper",
          "Value at Shelf Life", "95% CI Lower at SL", "95% CI Upper at SL",
          "Proposed LSL", "Proposed USL"), names(b$results_table))
      rdisp <- .rpt_drop_empty_cols(.rpt_display_df(b$results_table[, memo_cols, drop = FALSE]))
      doc <- flextable::body_add_flextable(doc, .rpt_table_ft(rdisp, size = 9))
    } else {
      doc <- officer::body_add_fpar(doc,
               .rpt_par_text("No stability results available.", 10, italic = TRUE, color = "#777777"))
    }
    doc <- officer::body_add_par(doc, "")

    # Per-group trend plots for this attribute, built from its plot specs via
    # build_stability_plot() (guarded so a plotting failure never aborts the
    # memo).
    if (length(b$plots) > 0 && exists("build_stability_plot", mode = "function")) {
      doc <- officer::body_add_fpar(doc, .rpt_par_text(
        if (multi) paste0("Figures — ", .rpt_chr(b$attribute)) else "Figures",
        12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
      for (spec in b$plots) {
        gg <- tryCatch(build_stability_plot(spec, annotate = TRUE), error = function(e) NULL)
        if (is.null(gg)) next
        lab <- if (!is.null(spec$label) && nzchar(spec$label)) spec$label else "Analysis group"
        doc <- officer::body_add_fpar(doc,
                 .rpt_par_text(paste0("Figure: ", lab), 10, TRUE, space_after = 2))
        doc <- tryCatch(
          officer::body_add_gg(doc, value = gg, width = 6.5, height = 3.4, res = 150, style = "Normal"),
          error = function(e) doc)
      }
      doc <- officer::body_add_par(doc, "")
    }

    if (multi && !.rpt_is_blank(b$attr_conclusion)) {
      doc <- officer::body_add_fpar(doc, .rpt_par_text(b$attr_conclusion, 11))
      doc <- officer::body_add_par(doc, "")
    }
  }

  doc <- officer::body_add_fpar(doc, .rpt_par_text("Conclusions", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
  doc <- officer::body_add_fpar(doc, .rpt_par_text(s$conclusion, 11))

  doc <- officer::body_add_fpar(doc, .rpt_par_text("References", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
  for (ref in m$references) doc <- officer::body_add_fpar(doc, .rpt_par_text(ref, 10, space_after = 2))
  for (p in m$paths)        doc <- officer::body_add_fpar(doc, .rpt_par_text(p, 10, space_after = 2))

  # ---- Appendix (landscape) or close the single portrait section -----------
  if (is.data.frame(m$appendix) && nrow(m$appendix) > 0) {
    doc <- officer::body_end_block_section(doc, officer::block_section(ps_portrait))
    doc <- officer::body_add_fpar(doc, .rpt_par_text("Appendix", 12, TRUE, space_after = 4, font = .RPT_FONT_HEAD))
    appx <- .rpt_display_df(m$appendix)
    appx_size <- if (ncol(appx) > 6) 7 else 8
    doc <- flextable::body_add_flextable(doc, .rpt_table_ft(appx, size = appx_size))
    doc <- officer::body_set_default_section(doc, ps_landscape)
  } else {
    doc <- officer::body_set_default_section(doc, ps_portrait)
  }

  print(doc, target = file)
  invisible(file)
}

# ---- HTML preview renderer (mirrors the docx) -------------------------------

# Render a ggplot to a base64 PNG data URI for inline embedding in the preview.
.rpt_gg_uri <- function(gg, width = 6.5, height = 3.4, dpi = 110) {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  ggplot2::ggsave(tmp, plot = gg, width = width, height = height, dpi = dpi)
  knitr::image_uri(tmp)
}

# render_report_html(): return a shiny::HTML fragment that mirrors the Word
# memo. Tables are produced with flextable::htmltools_value() from the SAME
# flextable builders used by render_report_docx(), so the preview matches the
# download. Pure: no side effects, no app wiring. Requires flextable (checked
# lazily); shiny + htmltools are core Shiny dependencies.
render_report_html <- function(report_model) {
  .rpt_require_pkgs("flextable")
  m <- report_model
  if (!is.list(m)) stop("report_model must be a list (from build_report_model()).")

  H <- htmltools::tags

  # flextable -> HTML, adapting to whatever args this flextable version supports.
  ftval <- function(ft, align = "center") {
    fmls <- names(formals(flextable::htmltools_value))
    args <- list(x = ft)
    if ("ft.align"  %in% fmls) args$ft.align  <- align
    if ("ft.shadow" %in% fmls) args$ft.shadow <- FALSE
    do.call(flextable::htmltools_value, args)
  }

  para <- function(text) H$p(.rpt_chr(text),
    style = "font-size:11pt; margin:0 0 6px 0; text-align:justify;")
  cap <- function(text) H$p(text,
    style = "font-size:11pt; font-weight:bold; margin:6px 0 2px 0;")
  sect <- function(title, ...) htmltools::tagList(
    H$h4(title, style = "font-family:Arial,sans-serif; font-size:12pt; font-weight:bold; margin:12px 0 4px 0;"), ...)

  # ---- Memo header ---------------------------------------------------------
  mh <- m$meta
  title <- H$h2("Memorandum",
    style = paste0("font-family:Arial,sans-serif; text-align:center; font-size:16pt; font-weight:bold; ",
                   "border-bottom:1px solid #000; padding-bottom:4px; margin:0 0 8px 0;"))
  dept1 <- H$p("Global Product Development & Supply",
    style = "font-family:Arial,sans-serif; text-align:center; font-weight:bold; font-size:12pt; margin:2px 0;")
  dept2 <- H$p("Global Statistics",
    style = "font-family:Arial,sans-serif; text-align:center; font-weight:bold; font-size:12pt; margin:2px 0 10px 0;")

  meta_df <- data.frame(
    L = c("DATE:", "TO:", "PERFORMED BY:", "VERIFIED BY:", "CC:", "SUBJECT:"),
    R = c(.rpt_chr(mh$date), .rpt_chr(mh$to), .rpt_chr(mh$performed_by),
          .rpt_chr(mh$verified_by), .rpt_chr(mh$cc), .rpt_chr(mh$subject)),
    check.names = FALSE, stringsAsFactors = FALSE)
  meta_tbl <- ftval(.rpt_borderless_ft(meta_df), align = "left")

  # ---- Executive Summary ---------------------------------------------------
  exec_head <- H$div("Executive Summary",
    style = "font-family:Arial,sans-serif; text-align:center; font-weight:bold; font-size:11pt; border:1px solid #000; padding:3px; margin:10px 0 0 0;")
  exec_tbl <- ftval(.rpt_exec_ft(m$exec_summary))

  # ---- Tables (same builders/display as the docx) --------------------------
  batch_html <- if (is.data.frame(m$batch_table))
    ftval(.rpt_table_ft(.rpt_display_df(m$batch_table), size = 9)) else
    H$p("Batch summary not available.", style = "font-style:italic; color:#777;")

  # One Results block per attribute, mirroring the docx: a single-attribute
  # memo is the one-element case with the classic Table 2 / Table 3 numbering.
  blocks_h <- if (is.list(m$attributes) && length(m$attributes) > 0) {
    m$attributes
  } else {
    pool_disp0 <- .rpt_poolability_display_table(m$poolability_table,
                                                 m$options$attribute)
    list(list(
      attribute         = m$options$attribute,
      results_intro     = m$sections$results$intro,
      attr_conclusion   = NULL,
      poolability_table = m$poolability_table,
      poolability_no    = if (is.data.frame(pool_disp0)) 2L else NA_integer_,
      results_table     = m$results_table,
      results_no        = if (is.data.frame(pool_disp0)) 3L else 2L,
      plots             = m$plots
    ))
  }
  multi_h <- length(blocks_h) > 1
  can_plot <- exists("build_stability_plot", mode = "function") &&
    requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("knitr", quietly = TRUE)

  results_blocks_html <- lapply(blocks_h, function(b) {
    pool_disp_h <- .rpt_poolability_display_table(b$poolability_table, b$attribute)
    pool_html <- if (is.data.frame(pool_disp_h)) {
      htmltools::tagList(
        cap(paste0("Table ", b$poolability_no, ": Poolability assessment results",
                   if (multi_h) paste0(" for ", .rpt_chr(b$attribute)) else "", ".")),
        ftval(.rpt_table_ft(.rpt_drop_empty_cols(.rpt_display_df(pool_disp_h)), size = 9)),
        H$div(style = "margin-bottom:8px;")
      )
    } else NULL

    res_html <- if (is.data.frame(b$results_table)) {
      memo_cols <- intersect(
        c("Attribute", "Group", "Model", "Slope", "Slope SE", "p-value", "RMSE",
          "Spec Lower", "Spec Upper",
          "Value at Shelf Life", "95% CI Lower at SL", "95% CI Upper at SL",
          "Proposed LSL", "Proposed USL"), names(b$results_table))
      rdisp <- .rpt_drop_empty_cols(.rpt_display_df(b$results_table[, memo_cols, drop = FALSE]))
      ftval(.rpt_table_ft(rdisp, size = 9))
    } else H$p("No stability results available.", style = "font-style:italic; color:#777;")

    # Per-group trend plots as inline base64 PNGs (mirrors the docx Figures).
    plots_html <- NULL
    if (length(b$plots) > 0 && can_plot) {
      imgs <- list()
      for (spec in b$plots) {
        gg <- tryCatch(build_stability_plot(spec, annotate = TRUE), error = function(e) NULL)
        if (is.null(gg)) next
        uri <- tryCatch(.rpt_gg_uri(gg), error = function(e) NULL)
        if (is.null(uri)) next
        lab <- if (!is.null(spec$label) && nzchar(spec$label)) spec$label else "Analysis group"
        imgs[[length(imgs) + 1]] <- htmltools::tagList(
          H$p(paste0("Figure: ", lab),
              style = "font-size:10pt; font-weight:bold; margin:6px 0 2px 0;"),
          H$img(src = uri, style = "max-width:100%; height:auto; margin-bottom:10px;"))
      }
      if (length(imgs) > 0)
        plots_html <- htmltools::tagList(
          H$h4(if (multi_h) paste0("Figures — ", .rpt_chr(b$attribute)) else "Figures",
               style = "font-family:Arial,sans-serif; font-size:12pt; font-weight:bold; margin:12px 0 4px 0;"),
          imgs)
    }

    htmltools::tagList(
      if (multi_h) H$h5(paste0("Results — ", .rpt_chr(b$attribute)),
                        style = paste0("font-family:Arial,sans-serif; font-size:11pt; ",
                                       "font-weight:bold; margin:10px 0 3px 0;")),
      para(b$results_intro),
      pool_html,
      cap(paste0("Table ", b$results_no, ": Summary of stability analysis results",
                 if (multi_h) paste0(" for ", .rpt_chr(b$attribute)) else "", ".")),
      res_html,
      plots_html,
      if (multi_h && !.rpt_is_blank(b$attr_conclusion)) para(b$attr_conclusion)
    )
  })

  refs <- htmltools::tagList(lapply(c(m$references, m$paths), function(r)
    H$p(r, style = "font-size:10pt; margin:1px 0;")))

  appendix_part <- if (is.data.frame(m$appendix) && nrow(m$appendix) > 0)
    htmltools::tagList(
      H$h4("Appendix", style = "font-family:Arial,sans-serif; font-size:12pt; font-weight:bold; margin:14px 0 4px 0;"),
      ftval(.rpt_table_ft(.rpt_display_df(m$appendix), size = 8))
    ) else NULL

  footer_note <- H$p("Page numbering appears in the downloaded Word document.",
    style = "text-align:center; color:#999; font-size:8pt; margin-top:14px;")

  s <- m$sections
  page <- H$div(
    style = paste0("font-family: 'Times New Roman', Times, serif; max-width: 8.5in; margin: 0 auto; ",
                   "padding: 0.75in; background:#fff; color:#000; border:1px solid #ddd;"),
    title, dept1, dept2, meta_tbl,
    exec_head, exec_tbl,
    sect("Background", para(s$background)),
    sect("Data Handling", para(s$data_handling$intro),
         cap("Table 1: Summary of batches included in the stability analysis."), batch_html),
    sect("Methodology", para(s$methodology)),
    sect("Results", results_blocks_html),
    sect("Conclusions", para(s$conclusion)),
    sect("References", refs),
    appendix_part,
    footer_note
  )

  shiny::HTML(as.character(page))
}

# ---- Optional data-lock form parsing ----------------------------------------

# Extract plain text from a data-lock form (PDF/DOCX/XLSX/CSV/TXT). Returns ""
# when the format is unsupported or the needed package is unavailable.
.rpt_extract_text <- function(path, ext) {
  ext <- tolower(ext)
  if (ext == "pdf") {
    if (!requireNamespace("pdftools", quietly = TRUE)) return("")
    paste(pdftools::pdf_text(path), collapse = "\n")
  } else if (ext == "docx") {
    if (!requireNamespace("officer", quietly = TRUE)) return("")
    df <- officer::docx_summary(officer::read_docx(path))
    paste(df$text[nzchar(df$text)], collapse = "\n")
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) return("")
    out <- character(0)
    for (s in readxl::excel_sheets(path)) {
      d <- tryCatch(as.data.frame(readxl::read_excel(path, sheet = s, col_names = FALSE)),
                    error = function(e) NULL)
      if (!is.null(d) && nrow(d) > 0) {
        out <- c(out, apply(d, 1, function(r) paste(r[!is.na(r)], collapse = " ")))
      }
    }
    paste(out, collapse = "\n")
  } else if (ext %in% c("csv", "txt")) {
    paste(readLines(path, warn = FALSE), collapse = "\n")
  } else {
    ""
  }
}

# Regex extraction of product/requestor fields from form text. Returns a named
# list (subset of the report metadata keys); missing fields are simply absent.
.rpt_extract_form_fields <- function(text) {
  if (is.null(text) || !nzchar(text)) return(list())
  t <- text
  after <- function(label) {
    re <- paste0("(?i)", label, "\\s*[:\\-]?\\s*(\\S[^\\n]*)")
    m <- regmatches(t, regexpr(re, t, perl = TRUE))
    if (length(m) == 0) return(NULL)
    val <- trimws(sub(re, "\\1", m, perl = TRUE))
    if (nzchar(val)) val else NULL
  }
  f <- list()
  v <- after("Generic\\s*Name");                       if (!is.null(v)) f$generic_name <- v
  v <- after("Trade\\s*Name");                         if (!is.null(v)) f$trade_name <- v
  dt <- after("Drug\\s*Substance\\s*/\\s*Drug\\s*Product")
  if (!is.null(dt)) {
    if (grepl("(?i)substance", dt, perl = TRUE)) f$ds_or_dp <- "Drug Substance"
    else if (grepl("(?i)product", dt, perl = TRUE)) f$ds_or_dp <- "Drug Product"
  }
  v <- after("(?:Applicable\\s*)?Storage\\s*Condition");  if (!is.null(v)) f$storage_condition <- v
  v <- after("(?:Applicable\\s*)?Package\\s*/?\\s*Strength"); if (!is.null(v)) f$package_strength <- v
  if (is.null(f$package_strength)) { v <- after("Package"); if (!is.null(v)) f$package_strength <- v }
  v <- after("(?:Applicable\\s*)?Markets?");            if (!is.null(v)) f$market <- v
  v <- after("(?:Request(?:ing)?\\s*Site|Site\\s*/\\s*Department)"); if (!is.null(v)) f$request_site <- v
  v <- after("(?:Requestor|Requested\\s*by|Submitted\\s*by)"); if (!is.null(v)) f$to <- v
  v <- after("(?:Age\\s*of\\s*(?:Stability\\s*)?Data|Data\\s*Age)"); if (!is.null(v)) f$data_age <- v
  v <- after("Purpose\\s*of\\s*(?:the\\s*)?Request");   if (!is.null(v)) f$purpose <- v
  if (is.null(f$purpose)) { v <- after("Purpose"); if (!is.null(v)) f$purpose <- v }
  v <- after("(?:#\\s*Release\\s*Lots|Number\\s*of\\s*Release\\s*Lots|Release\\s*Lots)")
  if (!is.null(v)) f$n_release_lots <- v
  f
}

# parse_datalock_form(): read a data-lock form and return extracted metadata
# fields (named list). Always safe: returns list() when the file is missing,
# unreadable, or the format is unsupported. `ext` defaults to the path's
# extension; Shiny upload temp files have no extension, so the caller should
# pass the original file name's extension.
parse_datalock_form <- function(path, ext = NULL) {
  if (is.null(path) || !file.exists(path)) return(list())
  if (is.null(ext) || !nzchar(ext)) ext <- tools::file_ext(path)
  text <- tryCatch(.rpt_extract_text(path, ext), error = function(e) "")
  .rpt_extract_form_fields(text)
}
