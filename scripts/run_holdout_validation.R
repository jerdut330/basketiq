source("global.R", encoding = "UTF-8")
assert_packages(c("arules", "fim4r", "data.table", "yaml", "callr", "ps", "digest", "jsonlite"))
args <- commandArgs(trailingOnly = TRUE)
if (any(startsWith(args, "--") & !args %in% c("--development", "--force")) || sum(!startsWith(args, "--")) > 1L) {
  stop("Usage: Rscript scripts/run_holdout_validation.R [holdout.yml] [--development] [--force]")
}
config_file <- (args[!startsWith(args, "--")])[1L]
settings <- yaml::read_yaml(if (is.na(config_file)) mba_path("config", "holdout_config.yml") else config_file)
if ("--development" %in% args) settings$benchmark$mode <- "development"
config <- benchmark_config(overrides = settings$benchmark)
path <- prepared_path()
if (is.null(path)) stop("Prepare the workbook with Rscript scripts/prepare_dataset.R before hold-out validation.")
job <- mba_path("results", "holdout", config$mode, run_id())
cat(run_holdout(path, config, settings$rules, settings$stability, job, force = "--force" %in% args), "\n")
