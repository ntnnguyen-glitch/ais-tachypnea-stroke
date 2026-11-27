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
  library(DBI); library(duckdb); library(sandwich)
  library(ggplot2); library(patchwork); library(officer); library(flextable); library(jsonlite); library(mice)
})
set.seed(20261127)
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)
dir.create(opt$output, showWarnings = FALSE, recursive = TRUE)

extracts <- list()
for (s in c("mimic", "eicu")) {
  cache <- file.path(opt$private, paste0(s, "_extract.rds"))
  if (!(opt$reuse && file.exists(cache))) extract_source(s, opt[[s]], "sql", opt$private)
  extracts[[s]] <- readRDS(cache)
}
built <- lapply(extracts, build_cohort)
cohorts <- lapply(built, `[[`, "data")
flows <- lapply(built, `[[`, "flow")

res <- run_analysis(cohorts)
res$flows <- flows
res$session <- utils::sessionInfo()
write.csv(res$estimates, file.path(opt$output, "estimates.csv"), row.names = FALSE)
write_json(list(gate = res$gate, flows = flows), file.path(opt$output, "summary.json"),
           auto_unbox = TRUE, pretty = TRUE)
if (!res$gate) {
  saveRDS(res, file.path(opt$output, "results.rds"))
  stop("Primary criterion not met in both databases; only primary estimates were written.")
}
for (s in names(res$baseline))
  write.csv(res$baseline[[s]]$table, file.path(opt$output, paste0("table1_", s, ".csv")), row.names = FALSE)
saveRDS(res, file.path(opt$output, "results.rds"))
make_tables(res, file.path(opt$output, "tables.docx"))
make_figures(res, file.path(opt$output, "figures"))
cat("Primary criterion met in both databases.\n")
