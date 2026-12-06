# Headless run of a stability_app-style R codebase (run_poolability_analysis + run_stability_analysis).
# Usage: Rscript run_stability.R config.json        (schema: assets/config_example.json, key "stability")
suppressPackageStartupMessages({ library(jsonlite); library(lmerTest); library(ggplot2) })
cfgall <- fromJSON(commandArgs(TRUE)[1], simplifyVector = FALSE); cfg <- cfgall$stability
out_dir <- cfgall$out_dir; dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
for (f in sort(list.files(file.path(cfg$app_dir, "R"), pattern = "\\.R$", full.names = TRUE))) source(f)
stopifnot(exists("run_poolability_analysis"), exists("run_stability_analysis"), exists("build_stability_plot"))

df <- read.csv(cfg$data, check.names = FALSE, stringsAsFactors = FALSE)
for (z in cfg$zero_is_missing) { n0 <- sum(df[[z]] == 0, na.rm = TRUE); df[[z]][which(df[[z]] == 0)] <- NA; cat(z, ": zeros set to NA:", n0, "\n") }
poolable <- unlist(cfg$poolable); nonpoolable <- unlist(cfg$nonpoolable)
pretty_group <- function(nm) { for (k in names(cfg$pretty)) nm <- gsub(k, cfg$pretty[[k]], nm, fixed = TRUE); nm }
nz <- function(x) if (is.null(x)) NA else x

for (r in cfg$attributes) {
  cat("\n==========", r$col, "(", r$spec, ") ==========\n")
  pool <- tryCatch(run_poolability_analysis(df, r$col, cfg$time_col, cfg$batch_col, poolable, nonpoolable, alpha = cfg$alpha_pool, batch_unit_mode = cfg$batch_unit_mode),
                   error = function(e) { cat("POOLABILITY ERROR:", conditionMessage(e), "\n"); NULL })
  ps <- NULL
  if (!is.null(pool)) {
    write.csv(pool$summary, file.path(out_dir, paste0("pool_summary_", r$tag, ".csv")), row.names = FALSE)
    write.csv(pool$anova, file.path(out_dir, paste0("pool_anova_", r$tag, ".csv")), row.names = FALSE)
    print(pool$summary[, intersect(c("group", "n", paste0("p(Time x ", poolable, ")"), "p(Time x all factors)", "poolable", "not_poolable_terms"), names(pool$summary))])
    # Split override: the app splits only on individual factor p-values. When it flags the JOINT factor-by-time
    # interaction as non-poolable while the individual terms are NA (fixed-effects fallback), force the split by
    # every poolable factor named in the term so the stability analysis honours the poolability result.
    ps <- pool$summary; ps$split_override <- ""
    for (i in seq_len(nrow(ps))) {
      npt <- as.character(ps$not_poolable_terms[i])
      if (length(npt) == 1 && !is.na(npt) && nzchar(npt) && grepl(" x ", npt, fixed = TRUE)) {
        facs <- intersect(trimws(unlist(strsplit(gsub(",", " x ", npt), " x "))), poolable)
        for (f in facs) { col <- paste0("p(Time x ", f, ")"); if (is.na(ps[[col]][i])) ps[[col]][i] <- 0 }
        ps$split_override[i] <- paste("Forced split by", paste(facs, collapse = " and "), "(joint interaction non-poolable)")
      }
    }
    if (any(nzchar(ps$split_override))) { print(ps[nzchar(ps$split_override), c("group", "split_override")]); write.csv(ps, file.path(out_dir, paste0("pool_summary_", r$tag, "_split_used.csv")), row.names = FALSE) }
  }
  stab <- tryCatch(run_stability_analysis(df, r$col, cfg$time_col, cfg$batch_col, poolable, nonpoolable, poolability_summary = ps, spec_type = r$spec,
                                          pool_alpha = cfg$alpha_pool, batch_unit_mode = cfg$batch_unit_mode, shelf_life = cfg$shelf_life, lsl = nz(r$lsl), usl = nz(r$usl)),
                   error = function(e) { cat("STABILITY ERROR:", conditionMessage(e), "\n"); NULL })
  if (is.null(stab)) next
  write.csv(stab$summary, file.path(out_dir, paste0("stab_summary_", r$tag, ".csv")), row.names = FALSE)
  print(stab$summary[, intersect(c("analysis_group", "n_batches", "alpha", "model_code", "worst_batch", "intercept", "slope", "slope_SE", "slope_p", "rmse",
                                   "slope_CI_lower", "slope_CI_upper", "value_shelf_lower", "value_shelf_upper", "proposed_LSL", "proposed_USL", "note"), names(stab$summary))], digits = 4)
  for (nm in names(stab$batch_tables)) write.csv(stab$batch_tables[[nm]], file.path(out_dir, paste0("sssi_", r$tag, "_", gsub("[^A-Za-z0-9]+", "_", nm), ".csv")), row.names = FALSE)
  for (nm in names(stab$plots)) {
    p <- tryCatch(build_stability_plot(stab$plots[[nm]]), error = function(e) { cat("plot err", nm, conditionMessage(e), "\n"); NULL }); if (is.null(p)) next
    nb <- stab$summary$n_batches[stab$summary$analysis_group == nm][1]; big <- isTRUE(nb > 12)
    p <- p + labs(title = paste0("Attribute: ", r$title), subtitle = paste0("Factor-level combination: ", pretty_group(nm)), y = r$title, x = "Time (month)") +
      theme(plot.title = element_text(size = 11, face = "bold"), plot.subtitle = element_text(size = 9), legend.title = element_text(size = 9),
            legend.text = element_text(size = if (big) 6.5 else 8), axis.title = element_text(size = 9), axis.text = element_text(size = 8))
    if (big) p <- p + guides(colour = guide_legend(ncol = 2), fill = guide_legend(ncol = 2))   # long legends overflow the 3.6-in height
    ggsave(file.path(out_dir, paste0("plot_", r$tag, "_", gsub("[^A-Za-z0-9]+", "_", nm), ".png")), p, width = if (big) 7.5 else 6.5, height = 3.6, dpi = 220)
  }
}

# All-data figure for attributes that cannot be modelled (e.g. impurities mostly below reporting limit)
for (a in cfg$all_data_figure_for) {
  sub <- df[!is.na(df[[a]]), ]; if (nrow(sub) == 0) next
  gcols <- unlist(cfg$all_data_figure_group_cols); sub$unit <- pretty_group(do.call(paste, sub[gcols]))
  cond_col <- nonpoolable[grepl("Condition", nonpoolable)][1]
  usl <- Filter(function(x) x$col == a, cfg$attributes); usl <- if (length(usl)) nz(usl[[1]]$usl) else NA
  p <- ggplot(sub, aes(.data[[cfg$time_col]], .data[[a]], colour = unit, shape = .data[[cond_col]])) + geom_point(size = 1.8, alpha = .8) +
    scale_x_continuous(breaks = seq(0, cfg$shelf_life, 3), limits = c(0, cfg$shelf_life)) + theme_bw(base_size = 9) +
    labs(x = "Time (month)", y = a, colour = "Batch unit", shape = "Condition", title = paste0("Attribute: ", a, ", all conditions and packaging"),
         subtitle = "Reportable values only (zeros = below reporting limit, excluded)") +
    theme(plot.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 7), legend.key.size = unit(0.4, "cm"))
  if (!is.na(usl)) p <- p + geom_hline(yintercept = usl, linetype = "dotted", colour = "firebrick") + annotate("text", x = 0, y = usl, label = sprintf("USL = %s", usl), vjust = -0.4, hjust = 0, size = 3, colour = "firebrick")
  ggsave(file.path(out_dir, paste0("figure_", gsub("[^A-Za-z0-9]+", "_", a), "_all_data.png")), p, width = 6.5, height = 4, dpi = 220)
}
cat("\nDONE stability ->", out_dir, "\n")
