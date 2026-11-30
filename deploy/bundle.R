source("global.R", encoding = "UTF-8")
assert_packages(c("arules", "data.table", "digest", "jsonlite"))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || dir.exists(args[[1L]]) || file.exists(args[[1L]]))
  stop("Usage: Rscript deploy/bundle.R <new destination folder>")
if (nzchar(Sys.getenv("MBA_STORAGE_DIR"))) stop("Unset MBA_STORAGE_DIR before bundling the local project.")

prepared <- prepared_path()
workbook <- default_workbook()
if (is.null(prepared) || !file.exists(workbook)) stop("Prepare the local Online Retail II workbook first.")
dataset <- readRDS(prepared)
if (!identical(digest::digest(file = workbook, algo = "sha256"), dataset$checksum))
  stop("The local workbook does not match the active prepared dataset.")

destination <- make_dir(args[[1L]])
seed <- file.path(destination, "deploy", "seed")
copy_file <- function(source, target) {
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(source, target, overwrite = FALSE, copy.date = TRUE)) stop("Could not copy ", source)
}
copy_tree <- function(source, target, pattern = NULL) {
  for (name in list.files(source, pattern = pattern, recursive = TRUE, all.files = TRUE))
    copy_file(file.path(source, name), file.path(target, name))
}

source_files <- c(".dockerignore", ".gitattributes", ".gitignore", "DESCRIPTION", "Dockerfile", "README.md",
  ".env.example", "app.R", "compose.yaml", "global.R", "renv.lock")
for (name in source_files) copy_file(mba_path(name), file.path(destination, name))
for (name in c("R", "config", "modules", "www", "scripts", "tests")) copy_tree(mba_path(name), file.path(destination, name))
for (name in c("bundle.R", "Caddyfile", "entrypoint.sh", "install.R", "serve.R", "storage.R"))
  copy_file(mba_path("deploy", name), file.path(destination, "deploy", name))

vendor <- mba_path("deploy", "vendor", "fim4r_1.8.tar.gz")
if (!file.exists(vendor)) vendor <- mba_path(".runtime", "fim4r_latest.tar.gz")
if (!file.exists(vendor)) {
  vendor <- tempfile(fileext = ".tar.gz")
  if (utils::download.file(MBA_FIM_URL, vendor, mode = "wb") != 0L) stop("Could not retrieve fim4r 1.8.")
}
if (digest::digest(file = vendor, algo = "sha256") != "ff788c43ed1d73fadffd45f9156f3be5a12537f6d27cddc811b2e79ce4e025e9")
  stop("The local fim4r archive does not match the pinned version.")
copy_file(vendor, file.path(destination, "deploy", "vendor", "fim4r_1.8.tar.gz"))
copy_file(workbook, file.path(seed, "data", "raw", basename(workbook)))
processed <- list.files(dirname(prepared), pattern = paste0("^", dataset$id, "([.]|-)"), full.names = TRUE)
for (file in processed) copy_file(file, file.path(seed, "data", "processed", basename(file)))
for (name in c("reports", "charts")) copy_tree(mba_path("results", name), file.path(seed, "results", name))

copy_benchmark <- function(source, target) {
  copy_tree(dirname(source), target, "[.](csv|json|rds)$")
  result <- readRDS(source)
  for (key in names(result$analysis)) {
    name <- basename(result$analysis[[key]]$path)
    transactions <- mba_path("data", "transactions", name)
    if (!file.exists(transactions)) stop("Missing archived transaction set ", name)
    bundled <- file.path(seed, "data", "transactions", name)
    if (!file.exists(bundled)) copy_file(transactions, bundled)
    result$analysis[[key]]$path <- name
  }
  result$path <- "result.rds"
  saveRDS(result, file.path(target, "result.rds"))
}

benchmarks <- 0L
holdouts <- 0L
for (kind in c("benchmarks", "holdout")) for (mode in c("research", "development")) {
  root <- mba_path("results", kind, mode)
  if (!dir.exists(root)) next
  for (folder in list.dirs(root, recursive = FALSE)) {
    file <- file.path(folder, "result.rds")
    if (!file.exists(file)) next
    job <- readRDS(file)
    if (!identical(job$data_id, dataset$id)) next
    target <- file.path(seed, "results", kind, mode, basename(folder))
    if (kind == "benchmarks") {
      copy_benchmark(file, target)
      benchmarks <- benchmarks + 1L
    } else {
      for (name in list.files(folder, pattern = "[.](csv|json|rds)$"))
        copy_file(file.path(folder, name), file.path(target, name))
      discovery <- file.path(folder, "discovery", "result.rds")
      if (!file.exists(discovery)) discovery <- job$discovery
      if (length(discovery) != 1L || !file.exists(discovery)) stop("Missing archived hold-out discovery result.")
      copy_benchmark(discovery, file.path(target, "discovery"))
      job$discovery <- "discovery/result.rds"
      saveRDS(job, file.path(target, "result.rds"))
      metadata_path <- file.path(target, "metadata.json")
      metadata <- jsonlite::read_json(metadata_path)
      metadata$discovery <- job$discovery
      write_json(metadata, metadata_path)
      holdouts <- holdouts + 1L
    }
  }
}
cat(sprintf("Bundled %s baskets, %d benchmark jobs and %d hold-out jobs in %s\n",
  format(dataset$transaction_count, big.mark = ","), benchmarks, holdouts,
  normalizePath(destination, winslash = "/", mustWork = TRUE)))
