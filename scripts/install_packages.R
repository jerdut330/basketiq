# Run from the project root in a clean R session.
source("config/settings.R", encoding = "UTF-8")
options(repos = c(CRAN = Sys.getenv("MBA_CRAN", "https://cloud.r-project.org")), timeout = 600)
local_library <- file.path(getwd(), ".runtime", "library")
dir.create(local_library, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(local_library, .libPaths()))
packages <- unique(c(MBA_PACKAGES, "visNetwork", "renv", "testthat"))
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) utils::install.packages(missing, lib = local_library)
if (!requireNamespace("fim4r", quietly = TRUE)) {
  source_path <- Sys.getenv("MBA_FIM4R_SOURCE", MBA_FIM_URL)
  message("Installing fim4r from ", source_path)
  utils::install.packages(source_path, lib = local_library, repos = NULL, type = "source")
}
missing <- c(packages, "fim4r")[!vapply(c(packages, "fim4r"), requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing after installation: ", paste(missing, collapse = ", "),
  ". See README.md for mirrors and Windows Rtools instructions.", call. = FALSE)
source("global.R", encoding = "UTF-8")
invisible(lapply(names(MBA_ALGORITHMS), backend_method))
message("R dependencies and all five fim4r entry points verified.")
