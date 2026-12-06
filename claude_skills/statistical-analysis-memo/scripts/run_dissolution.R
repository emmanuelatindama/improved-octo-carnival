# Dissolution risk assessment: REML variance components + simdisso() (USP <711> three-stage simulation).
# Usage: Rscript run_dissolution.R config.json      (schema: assets/config_example.json, key "dissolution")
#
# Estimator (reproduces the Domino dissolution app to 4 decimals): within each reported filter (storage condition,
# or the "Combined" pool), fit  y ~ 1 + (1 | Batch)  by REML on all vessels (all timepoints/strengths/packages pooled):
#   mu = fixed intercept, sigmaB = batch SD, sigmaW = residual SD, Std (memo column) = sqrt(sigmaB^2 + sigmaW^2).
suppressPackageStartupMessages({ library(jsonlite); library(lme4); library(ggplot2) })
cfgall <- fromJSON(commandArgs(TRUE)[1], simplifyVector = FALSE); cfg <- cfgall$dissolution
out_dir <- cfgall$out_dir; dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
pdf(NULL)                                   # simdisso() calls hist(); keep it off the file system
source(cfg$simdisso_file, local = FALSE); stopifnot(exists("simdisso"))

dd <- read.csv(cfg$data, check.names = FALSE, stringsAsFactors = FALSE)
for (col in names(cfg$exclude)) { n0 <- nrow(dd); dd <- dd[!(dd[[col]] %in% unlist(cfg$exclude[[col]])), ]; cat("excluded", n0 - nrow(dd), "rows where", col, "in", paste(unlist(cfg$exclude[[col]]), collapse = "/"), "\n") }
estimate_vc <- function(sub, col) {
  d <- data.frame(y = as.numeric(sub[[col]]), Batch = factor(sub[[cfg$batch_col]])); d <- d[!is.na(d$y), ]
  fit <- lmer(y ~ 1 + (1 | Batch), data = d, REML = TRUE); v <- as.data.frame(VarCorr(fit))
  sB <- v$sdcor[v$grp == "Batch"]; sW <- v$sdcor[v$grp == "Residual"]
  list(mu = unname(fixef(fit)[1]), sigmaB = sB, sigmaW = sW, std = sqrt(sB^2 + sW^2), n_obs = nrow(d), n_batches = nlevels(droplevels(d$Batch)))
}
nt <- unlist(cfg$ntabs); rows <- list()
for (tb in cfg$tables) for (cond in c(unlist(cfg$all_conditions), "Combined")) {
  sub <- if (cond == "Combined") dd[dd[[cfg$condition_col]] %in% unlist(cfg$combined_from), ] else dd[dd[[cfg$condition_col]] == cond, ]
  if (nrow(sub) == 0) next
  for (col in unlist(tb$cols)) {
    v <- estimate_vc(sub, col)
    out <- simdisso(Q = tb$Q, mu = v$mu, sigmaB = v$sigmaB, sigmaW = v$sigmaW, simsiz = cfg$simsiz, ntabs1 = nt[1], ntabs2 = nt[2], ntabs3 = nt[3], seed = cfg$seed)
    pr <- out["probs", c("Prob (Stage I)", "Prob (Stage II)", "Prob (Stage III)")]
    rows[[length(rows) + 1]] <- data.frame(table = tb$name, Condition = if (cond == "Combined") "Combined" else cfg$condition_labels[[cond]], cond_code = cond,
      Time = as.integer(sub("min", "", col)), Q = tb$Q, Mean = v$mu, Std = v$std, sigmaB = v$sigmaB, sigmaW = v$sigmaW, n_obs = v$n_obs, n_batches = v$n_batches,
      P1 = unname(pr[1]), P2 = unname(pr[2]), P3 = unname(pr[3]), Overall = unname(out["overall prob", "Prob (Stage III)"]), reported = cond == "Combined" || cond %in% unlist(cfg$report_conditions))
  }
}
res <- do.call(rbind, rows); write.csv(res, file.path(out_dir, "dissolution_results.csv"), row.names = FALSE); print(res, digits = 4)

# Trend figures: batch means of the plotted time point over time, faceted by package x strength (one figure per reported condition)
pl <- cfg$plot
if (!is.null(pl)) {
  tcol <- grep("Time|Month", names(dd), value = TRUE)[1]
  agg <- aggregate(dd[pl$value_col], by = dd[c(cfg$condition_col, tcol, cfg$batch_col, pl$strength_col, pl$package_col, pl$dose_col)], FUN = mean)
  names(agg)[1:6] <- c("cond", "time", "Batch", "Strength", "pkg", "dose")
  pretty <- cfgall$stability$pretty; for (k in names(pretty)) { agg$pkg <- gsub(k, pretty[[k]], agg$pkg, fixed = TRUE); agg$dose <- gsub(k, pretty[[k]], agg$dose, fixed = TRUE) }
  agg$Strength <- factor(agg$Strength, levels = intersect(unlist(pl$strength_order), unique(agg$Strength)))
  agg$dose_lab <- ifelse(grepl("Bottle", agg$pkg, ignore.case = TRUE), agg$dose, "Blister"); agg$unit <- paste(agg$Batch, agg$dose_lab)
  for (cond in unlist(cfg$report_conditions)) {
    a <- agg[agg$cond == cond, ]; if (nrow(a) == 0) next
    p <- ggplot(a, aes(time, .data[[pl$value_col]], colour = Batch, linetype = dose_lab, shape = dose_lab, group = unit)) + geom_line(alpha = .7) + geom_point(size = 1.7) +
      geom_hline(yintercept = pl$Q, colour = "black") + annotate("text", x = 0, y = pl$Q, label = paste0("Q = ", pl$Q), vjust = -0.4, hjust = 0, size = 2.8) +
      facet_grid(pkg ~ Strength) + scale_x_continuous(breaks = seq(0, 24, 3), limits = c(0, 24)) + coord_cartesian(ylim = c(pl$Q - 2, 100)) + theme_bw(base_size = 9) +
      labs(x = "Time (month)", y = paste0("Dissolution mean at ", pl$value_col, " (%)"), colour = "Batch", linetype = "Dosage unit", shape = "Dosage unit",
           title = paste0("Dissolution (", pl$value_col, ") by packaging and strength: ", cfg$condition_labels[[cond]]), subtitle = "Observed batch means (mean of vessels) at each timepoint") +
      theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 8), legend.text = element_text(size = 7), legend.key.size = unit(0.35, "cm"))
    ggsave(file.path(out_dir, paste0("disso_plot_", cond, ".png")), p, width = 6.5, height = 4.6, dpi = 220)
  }
}
cat("\nDONE dissolution ->", out_dir, "\n")
