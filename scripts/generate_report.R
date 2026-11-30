source("global.R", encoding = "UTF-8")
assert_packages(c("data.table", "arules"))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 3L) stop("Usage: Rscript scripts/generate_report.R [output.md] [benchmark-result.rds] [holdout-result.rds]")
defaults <- c(mba_path("results", "reports", "research-summary.md"),
              if (length(args) < 2L) "" else args[[2L]], if (length(args) < 3L) "" else args[[3L]])
if (length(args)) defaults[seq_along(args)] <- args
data_path <- prepared_path()
data <- if (!is.null(data_path)) readRDS(data_path)
benchmark <- if (nzchar(defaults[[2L]])) readRDS(defaults[[2L]]) else read_latest(mba_path("results", "benchmarks", "research"))
holdout <- if (nzchar(defaults[[3L]])) readRDS(defaults[[3L]]) else {
  dirs <- list.dirs(mba_path("results", "holdout", "research"), recursive = FALSE)
  paths <- file.path(dirs, "result.rds")
  paths <- paths[file.exists(paths)]
  if (length(paths)) readRDS(paths[which.max(file.mtime(paths))])
}
if (!is.null(benchmark) && !identical(benchmark$data_id, data$id)) stop("Benchmark data fingerprint differs from the selected dataset.")
if (!is.null(holdout) && (!identical(holdout$data_id, data$id) || (!is.null(benchmark) && !identical(holdout$mode, benchmark$config$mode)))) {
  stop("Hold-out dataset or workspace differs from the report selection.")
}
groups <- benchmark$verification$configurations
if (!is.null(groups)) groups <- groups[fully_validated == TRUE][order(-fraction, support)]
selected <- if (!is.null(groups) && nrow(groups)) benchmark$analysis[[config_key(groups$fraction[[1L]], groups$support[[1L]])]]
rules <- if (is.null(selected)) empty_rules() else filter_rules(selected$rules)
make_dir(dirname(defaults[[1L]]))
cat(research_report(defaults[[1L]], data, benchmark, holdout, rules), "\n")
