# Inspect stability / dissolution CSVs before any analysis.
# Usage: Rscript inspect_data.R <stability.csv> [dissolution.csv]
args <- commandArgs(TRUE)
is_resp <- function(n) grepl("TestArticle|Assay|Impurity|Karl|Nitro|Dissol|^[0-9]+min$", n)
st <- read.csv(args[1], check.names = FALSE, stringsAsFactors = FALSE)
cat("######## STABILITY:", args[1], "\n", nrow(st), "rows;", ncol(st), "cols\n")
cat("columns:", paste(names(st), collapse = ", "), "\n\n")
fac <- setdiff(names(st), c(names(st)[is_resp(names(st))], "Replicate"))
for (c in fac) cat(sprintf("%-20s %s\n", paste0(c, ":"), paste(names(table(st[[c]])), table(st[[c]]), sep = "=", collapse = ", ")))
time_col <- grep("Time|Month", names(st), value = TRUE)[1]; cond_col <- grep("Condition", names(st), value = TRUE)[1]
unit_cols <- setdiff(fac, c(time_col, cond_col))
cat("\n-- batch-unit inventory (rows per condition)\n"); print(table(do.call(paste, st[unit_cols]), st[[cond_col]]))
cat("\n-- rows per timepoint\n"); print(table(do.call(paste, st[unit_cols]), st[[time_col]]))
cat("\n-- max timepoint per unit\n"); print(tapply(st[[time_col]], do.call(paste, st[unit_cols]), max))
cat("\n-- responses\n")
for (a in names(st)[is_resp(names(st)) & !grepl("TestArticle", names(st))])
  cat(sprintf("%-28s n=%d  NA=%d  zeros=%d  range=[%s]\n", a, sum(!is.na(st[[a]])), sum(is.na(st[[a]])), sum(st[[a]] == 0, na.rm = TRUE), paste(range(st[[a]], na.rm = TRUE), collapse = ", ")))
cat("\nNOTE: zeros in impurity-type columns usually mean 'below reporting limit' -> treat as missing in the analysis.\n")
if (length(args) > 1) {
  di <- read.csv(args[2], check.names = FALSE, stringsAsFactors = FALSE)
  cat("\n######## DISSOLUTION:", args[2], "\n", nrow(di), "rows;", ncol(di), "cols\n")
  cat("columns:", paste(names(di), collapse = ", "), "\n")
  for (c in setdiff(names(di), names(di)[grepl("^[0-9]+min$|TestArticle", names(di))])) cat(sprintf("%-20s %s\n", paste0(c, ":"), paste(names(table(di[[c]])), table(di[[c]]), sep = "=", collapse = ", ")))
  cat("NA counts:", paste(names(di), colSums(is.na(di)), sep = "=", collapse = ", "), "\n")
  cc <- grep("Condition", names(di), value = TRUE)[1]; print(table(di$Batch, di[[cc]]))
}
