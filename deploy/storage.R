initialize_storage <- function(root, seed) {
  if (!dir.exists(root)) dir.create(root, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(root)) stop("Could not create the BasketIQ storage directory.")
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  Sys.setenv(MBA_STORAGE_DIR = root)
  marker <- file.path(root, ".basketiq-seeded")
  if (!nzchar(seed) || !dir.exists(seed) || file.exists(marker)) return(invisible(root))

  files <- list.files(seed, recursive = TRUE)
  if (!length(files)) return(invisible(root))
  for (name in files) {
    destination <- file.path(root, name)
    if (file.exists(destination)) next
    dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
    temporary <- tempfile(".seed-", tmpdir = dirname(destination))
    if (!file.copy(file.path(seed, name), temporary, copy.date = TRUE) ||
        !file.rename(temporary, destination)) {
      unlink(temporary)
      stop("Could not seed BasketIQ storage at ", destination)
    }
  }
  if (!file.create(marker)) stop("Could not mark the BasketIQ storage as seeded.")
  invisible(root)
}
