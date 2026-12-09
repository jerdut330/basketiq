# Copies the small, human-readable files of the latest benchmark run into
# results/published/benchmark/, which is tracked by git (results/benchmarks/ is not).
# Usage: Rscript scripts/publish_results.R [path/to/run-folder]
source("global.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
source_dir <- if (length(args)) args[[1L]] else {
  runs <- list.files(mba_path("results", "benchmarks", "research"), "^result\\.rds$", recursive = TRUE, full.names = TRUE)
  runs <- runs[!grepl("/cache/", runs)]
  if (!length(runs)) stop("No benchmark run found. Run Rscript scripts/run_benchmarks.R first.")
  dirname(runs[which.max(file.mtime(runs))])
}
files <- c("metadata.json", "summary.csv", "runs.csv", "correctness.csv", "configurations.csv", "discrepancies.csv")
files <- files[file.exists(file.path(source_dir, files))]
target <- make_dir(mba_path("results", "published", "benchmark"))
unlink(list.files(target, full.names = TRUE))
stopifnot(all(file.copy(file.path(source_dir, files), target, overwrite = TRUE)))
writeLines(c(paste("Source run:", basename(source_dir)), paste("Published:", format(Sys.time(), tz = "UTC", usetz = TRUE))),
           file.path(target, "SOURCE.txt"))
sizes <- file.size(file.path(target, c(files, "SOURCE.txt")))
cat(sprintf("Published %d files (%.0f KB) to %s\n", length(sizes), sum(sizes) / 1024, target))
