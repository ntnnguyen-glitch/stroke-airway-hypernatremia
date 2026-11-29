# Early documented invasive airway and subsequent hypernatremia after acute stroke.
# Full workflow: extraction, landmark cohorts, analyses, tables and figures.
# Usage:
#   Rscript run_all.R --mimic /path/to/mimic-iv-3.1 --eicu /path/to/eicu-crd-2.0 \
#     --private /path/to/private-cache --output results [--reuse]

args <- commandArgs(trailingOnly = TRUE)
opt <- list(private = "private", output = "results", reuse = FALSE)
i <- 1
while (i <= length(args)) {
  key <- sub("^--", "", args[i])
  if (key == "reuse") { opt$reuse <- TRUE; i <- i + 1; next }
  opt[[key]] <- args[i + 1]; i <- i + 2
}

suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(sandwich); library(mice)
  library(ggplot2); library(patchwork); library(officer); library(flextable); library(jsonlite)
})
set.seed(20261129)
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)
dir.create(opt$output, showWarnings = FALSE, recursive = TRUE)

extracts <- list()
for (s in c("mimic", "eicu")) {
  cache <- file.path(opt$private, paste0(s, "_extract.rds"))
  if (!(opt$reuse && file.exists(cache))) extract_source(s, opt[[s]], "sql", opt$private)
  extracts[[s]] <- readRDS(cache)
}
cohorts <- lapply(names(extracts), function(s) build_cohort(extracts[[s]], s))
names(cohorts) <- names(extracts)

res <- run_analysis(cohorts)
res$session <- utils::sessionInfo()
write.csv(res$estimates, file.path(opt$output, "estimates.csv"), row.names = FALSE)
if (!res$gate) {
  saveRDS(res, file.path(opt$output, "results.rds"))
  stop("Primary criterion not met in both databases; only primary estimates were written.")
}
saveRDS(res, file.path(opt$output, "results.rds"))
export_descriptions(res, opt$output)
make_tables(res, file.path(opt$output, "tables.docx"))
make_figures(res, file.path(opt$output, "figures"))
cat("Primary criterion met in both databases.\n")
