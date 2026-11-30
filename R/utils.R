`%||%` <- function(value, fallback) if (is.null(value) || !length(value)) fallback else value

mba_path <- function(...) {
  parts <- list(...)
  storage <- Sys.getenv("MBA_STORAGE_DIR")
  if (nzchar(storage) && length(parts) && length(parts[[1L]]) == 1L) {
    if (parts[[1L]] %in% c("data", "results")) return(file.path(storage, ...))
    if (identical(parts[[1L]], ".runtime") && length(parts) >= 2L && identical(parts[[2L]], "presets")) {
      return(do.call(file.path, c(list(storage), parts[-1L])))
    }
  }
  file.path(MBA_ROOT, ...)
}

make_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

# Publish complete files using a same-directory rename. Cache filenames are immutable.
publish_rds <- function(value, path) {
  make_dir(dirname(path))
  temporary <- tempfile(".writing-", tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(value, temporary)
  if (!file.exists(path) && !file.rename(temporary, path) && !file.exists(path)) {
    stop("Could not publish ", path, call. = FALSE)
  }
  invisible(path)
}

write_csv <- function(table, path) {
  make_dir(dirname(path))
  data.table::fwrite(table, path, na = "NA")
  invisible(path)
}

write_json <- function(value, path) {
  make_dir(dirname(path))
  jsonlite::write_json(value, path, pretty = TRUE, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  invisible(path)
}

read_latest <- function(path, pattern = "^result\\.rds$") {
  files <- list.files(path, pattern = pattern, full.names = TRUE, recursive = TRUE)
  if (!length(files)) return(NULL)
  readRDS(files[which.max(file.mtime(files))])
}

with_fixed_seed <- function(seed, expression) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  })
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  force(expression)
}

one_number <- function(x, label, lower, upper = Inf, integer = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < lower || x > upper ||
      (integer && x != floor(x))) {
    stop(label, " must be ", if (integer) "an integer" else "a number", " between ", lower, " and ", upper, ".", call. = FALSE)
  }
  x
}

key_for <- function(items) paste(sort(items, method = "radix"), collapse = "|")

run_id <- function() paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC"), "-", Sys.getpid())

assert_packages <- function(packages = c(MBA_PACKAGES, "fim4r")) {
  absent <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing R packages: ", paste(absent, collapse = ", "),
    ". Run Rscript scripts/install_packages.R. For fim4r on Windows, install matching Rtools.", call. = FALSE)
  invisible(TRUE)
}
