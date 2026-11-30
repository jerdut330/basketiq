source("global.R", encoding = "UTF-8")
assert_packages(c("arules", "fim4r", "data.table", "yaml", "callr", "ps", "digest", "jsonlite"))
args <- commandArgs(trailingOnly = TRUE)
if (any(startsWith(args, "--") & !args %in% c("--development", "--force")) || sum(!startsWith(args, "--")) > 1L) {
  stop("Usage: Rscript scripts/run_benchmarks.R [config.yml] [--development] [--force]")
}
config_file <- (args[!startsWith(args, "--")])[1L]
overrides <- if ("--development" %in% args) list(mode = "development") else list()
config <- if (is.na(config_file)) benchmark_config(overrides = overrides) else benchmark_config(config_file, overrides)
path <- prepared_path()
if (is.null(path)) stop("Prepare the workbook with Rscript scripts/prepare_dataset.R before benchmarking.")
job <- mba_path("results", "benchmarks", config$mode, run_id())
cat(run_benchmark(path, config, job, force = "--force" %in% args), "\n")
