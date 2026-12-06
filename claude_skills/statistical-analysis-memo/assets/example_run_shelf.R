# Headless stability_app run for the shelf-life memos (26-0184 batch process / 26-0185 continuous process)
# Usage: Rscript run_shelf.R <study_dir> <0184|0185>
args <- commandArgs(TRUE); study <- args[1]; st <- args[2]
suppressPackageStartupMessages({ library(lmerTest); library(ggplot2); library(lme4) })
app_dir <- "C:/Users/atindame/OneDrive - Bristol Myers Squibb/Documents/Ongoing_projects/Stability/stability_app"
out_dir <- file.path(study, "out"); dir.create(out_dir, showWarnings = FALSE)
for (f in sort(list.files(file.path(app_dir, "R"), pattern = "\\.R$", full.names = TRUE))) source(f)

cfg <- if (st == "0184") list(assay = "Assay", poolable = c("Strength", "Dosage"), nonpoolable = c("Storage_Condition", "Package"),
                              pkg = "Package", dose = "Dosage", d_pkg = "Package", d_dose = "Dosage") else
                         list(assay = "Assay-(Drug-Product)", poolable = c("Strength", "Column3"), nonpoolable = c("Storage_Condition", "Container"),
                              pkg = "Container", dose = "Column3", d_pkg = "Column4", d_dose = "Column3")

df <- read.csv(file.path(study, "stability.csv"), check.names = FALSE, stringsAsFactors = FALSE)
# Impurity-Degradants: 0 = below reporting limit -> treated as missing (same convention as the app / parent memos)
n0 <- sum(df[["Impurity-Degradants"]] == 0, na.rm = TRUE); df[["Impurity-Degradants"]][df[["Impurity-Degradants"]] == 0] <- NA
cat("Impurity zeros set to NA:", n0, "of", nrow(df), "\n")

responses <- list(
  list(col = cfg$assay,               spec = "two.sided", tag = "assay",    title = "Assay %",             lsl = 90,  usl = 110),
  list(col = "Impurity-Degradants",   spec = "upper",     tag = "impurity", title = "Impurities %",        lsl = NA,  usl = 1.5),
  list(col = "Karl-Fischer",          spec = "upper",     tag = "kf",       title = "Karl-Fischer (WC) %", lsl = NA,  usl = 6.0))

pretty_group <- function(nm) {
  s <- gsub("10-Dosage-Unit|10-DU", "10-count", nm); s <- gsub("60-Dosage-Unit|60-DU", "60-count", s)
  s <- gsub("95-cc-HDPE-Bottle", "HDPE Bottle", s); s <- gsub("PVC/Aclar-Clear-Blister", "PVC/Aclar Blister", s); s <- gsub("AMSKY-BLISTER-\\(HDPE\\)", "AMSKY Blister", s)
  s
}
for (r in responses) {
  cat("\n==========", r$col, "(", r$spec, ") ==========\n")
  pool <- tryCatch(run_poolability_analysis(df, r$col, "Timepoint_Month", "Batch", cfg$poolable, cfg$nonpoolable, alpha = 0.05, batch_unit_mode = "nested"),
                   error = function(e) { cat("POOLABILITY ERROR:", conditionMessage(e), "\n"); NULL })
  if (!is.null(pool)) {
    write.csv(pool$summary, file.path(out_dir, paste0("pool_summary_", r$tag, ".csv")), row.names = FALSE)
    write.csv(pool$anova, file.path(out_dir, paste0("pool_anova_", r$tag, ".csv")), row.names = FALSE)
    print(pool$summary[, intersect(c("group", "n", paste0("p(Time x ", cfg$poolable, ")"), "poolable", "not_poolable_terms"), names(pool$summary))])
    # Split override: when the app flags the joint factor-by-time interaction (e.g. "Strength x Dosage") as non-poolable
    # but the individual factor p-values are inestimable (NA), determine_split_factors() would not split. To honour the
    # poolability result, force a split by every factor named in the interaction term.
    ps <- pool$summary; ps$split_override <- ""
    for (i in seq_len(nrow(ps))) {
      npt <- as.character(ps$not_poolable_terms[i])
      if (length(npt) == 1 && !is.na(npt) && nzchar(npt) && grepl(" x ", npt, fixed = TRUE)) {
        facs <- trimws(unlist(strsplit(gsub(",", " x ", npt), " x ")))
        for (f in intersect(facs, cfg$poolable)) { col <- paste0("p(Time x ", f, ")"); if (is.na(ps[[col]][i])) ps[[col]][i] <- 0 }
        ps$split_override[i] <- paste("Forced split by", paste(intersect(facs, cfg$poolable), collapse = " and "), "(joint interaction non-poolable)")
      }
    }
    pool$summary <- ps   # original (un-overridden) summary already written above
    write.csv(ps, file.path(out_dir, paste0("pool_summary_", r$tag, "_split_used.csv")), row.names = FALSE)
    if (any(nzchar(ps$split_override))) print(ps[nzchar(ps$split_override), c("group", "split_override")])
  }
  stab <- tryCatch(run_stability_analysis(df, r$col, "Timepoint_Month", "Batch", cfg$poolable, cfg$nonpoolable,
                                          poolability_summary = if (is.null(pool)) NULL else pool$summary, spec_type = r$spec, pool_alpha = 0.05,
                                          batch_unit_mode = "nested", shelf_life = 24, lsl = r$lsl, usl = r$usl),
                   error = function(e) { cat("STABILITY ERROR:", conditionMessage(e), "\n"); NULL })
  if (!is.null(stab)) {
    write.csv(stab$summary, file.path(out_dir, paste0("stab_summary_", r$tag, ".csv")), row.names = FALSE)
    print(stab$summary[, intersect(c("analysis_group", "n_batches", "alpha", "model_code", "worst_batch", "intercept", "slope", "slope_SE", "slope_p", "rmse",
                                     "slope_CI_lower", "slope_CI_upper", "value_shelf_lower", "value_shelf_upper", "note"), names(stab$summary))], digits = 4)
    for (nm in names(stab$batch_tables)) write.csv(stab$batch_tables[[nm]], file.path(out_dir, paste0("sssi_", r$tag, "_", gsub("[^A-Za-z0-9]+", "_", nm), ".csv")), row.names = FALSE)
    for (nm in names(stab$plots)) {
      p <- tryCatch(build_stability_plot(stab$plots[[nm]]), error = function(e) { cat("plot err", nm, conditionMessage(e), "\n"); NULL })
      if (is.null(p)) next
      nb <- stab$summary$n_batches[stab$summary$analysis_group == nm][1]
      p <- p + labs(title = paste0("Attribute: ", r$title), subtitle = paste0("Factor-level combination: ", pretty_group(nm)), y = r$title, x = "Time (month)") +
        theme(plot.title = element_text(size = 11, face = "bold"), plot.subtitle = element_text(size = 9), legend.title = element_text(size = 9),
              legend.text = element_text(size = if (isTRUE(nb > 12)) 6.5 else 8), axis.title = element_text(size = 9), axis.text = element_text(size = 8))
      if (isTRUE(nb > 12)) p <- p + guides(colour = guide_legend(ncol = 2), fill = guide_legend(ncol = 2))
      ggsave(file.path(out_dir, paste0("plot_", r$tag, "_", gsub("[^A-Za-z0-9]+", "_", nm), ".png")), p, width = if (isTRUE(nb > 12)) 7.5 else 6.5, height = 3.6, dpi = 220)
    }
  }
}

# Figure 1-style plot of all impurity data (raw), all conditions/packaging
imp <- df[!is.na(df[["Impurity-Degradants"]]), ]
if (nrow(imp) > 0) {
  imp$unit <- do.call(paste, c(imp[c("Batch", cfg$pkg, "Strength", cfg$dose)], sep = " "))
  imp$unit <- pretty_group(imp$unit)
  p <- ggplot(imp, aes(Timepoint_Month, `Impurity-Degradants`, colour = unit, shape = Storage_Condition)) + geom_point(size = 1.8, alpha = .8) +
    geom_hline(yintercept = 1.5, linetype = "dotted", colour = "firebrick") + annotate("text", x = 0, y = 1.5, label = "USL = 1.5", vjust = -0.4, hjust = 0, size = 3, colour = "firebrick") +
    scale_x_continuous(breaks = seq(0, 24, 3), limits = c(0, 24)) + labs(x = "Time (month)", y = "Impurities %", colour = "Batch unit", shape = "Condition",
    title = "Attribute: Impurity-Degradants, all conditions and packaging", subtitle = "Reportable values only (zeros = below reporting limit, excluded)") + theme_bw(base_size = 9) +
    theme(plot.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 7), legend.key.size = unit(0.4, "cm"))
  ggsave(file.path(out_dir, "figure1_impurities_all.png"), p, width = 6.5, height = 4, dpi = 220)
  cat("impurity raw points:", nrow(imp), "\n")
}

# ---------------------------------------------------------------- Dissolution (REML + simdisso), 80Q @ 30 min
pdf(NULL)
source("C:/Users/atindame/OneDrive - Bristol Myers Squibb/Documents/Ongoing_projects/Dissolution - Sean/simdisso_fn -DPD Statistics.R", local = FALSE)
dd <- read.csv(file.path(study, "dissolution.csv"), check.names = FALSE, stringsAsFactors = FALSE)
cond_label <- c("25C60RH" = "25\u00b0C / 60% RH", "30C75RH" = "30\u00b0C / 75% RH", "40C75RH" = "40\u00b0C / 75% RH", "Combined" = "Combined")
run_set <- function(data, setname) {
  rows <- list()
  for (cond in c("25C60RH", "30C75RH", "40C75RH", "Combined")) {
    sub <- if (cond == "Combined") data[data$Condition %in% c("25C60RH", "30C75RH"), ] else data[data$Condition == cond, ]
    r <- run_simdisso(sub, value_col = "30min", Q = 80)
    e <- r$estimates; pr <- r$simdisso["probs", c("Prob (Stage I)", "Prob (Stage II)", "Prob (Stage III)")]
    rows[[length(rows) + 1]] <- data.frame(set = setname, Condition = cond_label[[cond]], Time = 30, Q = 80, Mean = e$mu, Std = e$total_sd, sigmaB = e$sigmaB, sigmaW = e$sigmaW,
      n_obs = e$n_obs, n_batches = e$n_batches, P1 = unname(pr[1]), P2 = unname(pr[2]), P3 = unname(pr[3]), Overall = unname(r$simdisso["overall prob", "Prob (Stage III)"]))
  }
  do.call(rbind, rows)
}
res <- run_set(dd, "all_containers")
if (st == "0185") res <- rbind(res, run_set(dd[dd$Column4 != "AMSKY-BLISTER-(HDPE)", ], "excl_AMSKY"))
write.csv(res, file.path(out_dir, "dissolution_results.csv"), row.names = FALSE); print(res, digits = 4)

# Dissolution plots: 30-min mean per batch x package x strength (x dosage) over time, faceted by package x strength, per condition
dd$pkg <- pretty_group(dd[[cfg$d_pkg]]); dd$dose <- pretty_group(dd[[cfg$d_dose]])
agg <- aggregate(dd["30min"], by = dd[c("Condition", "Timepoint_Month", "Batch", "Strength", "pkg", "dose")], FUN = mean)
agg$unit <- ifelse(grepl("Bottle", agg$pkg), paste(agg$Batch, agg$dose), agg$Batch)
agg$Strength <- factor(agg$Strength, levels = c("10-mg", "60-mg", "120-mg"))
for (cond in c("25C60RH", "30C75RH")) {
  a <- agg[agg$Condition == cond, ]
  if (st == "0185") a <- a[a$pkg != "AMSKY Blister", ]
  a$dose_lab <- ifelse(grepl("Bottle", a$pkg), a$dose, "Blister")
  p <- ggplot(a, aes(Timepoint_Month, `30min`, colour = Batch, linetype = dose_lab, shape = dose_lab, group = unit)) + geom_line(alpha = .7) + geom_point(size = 1.7) +
    geom_hline(yintercept = 80, colour = "black") + annotate("text", x = 0, y = 80, label = "Q = 80", vjust = -0.4, hjust = 0, size = 2.8) +
    facet_grid(pkg ~ Strength) + scale_x_continuous(breaks = seq(0, 24, 3), limits = c(0, 24)) + coord_cartesian(ylim = c(78, 100)) +
    labs(x = "Time (month)", y = "Dissolution mean at 30 min (%)", colour = "Batch", linetype = "Dosage unit", shape = "Dosage unit",
         title = paste0("Dissolution (30 min) by packaging and strength: ", cond_label[[cond]]),
         subtitle = "Observed batch means (mean of vessels) at each timepoint") + theme_bw(base_size = 9) +
    theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 8), legend.text = element_text(size = 7), legend.key.size = unit(0.35, "cm"))
  ggsave(file.path(out_dir, paste0("disso_plot_", cond, ".png")), p, width = 6.5, height = 4.6, dpi = 220)
}
cat("\nDONE\n")
