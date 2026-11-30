source("global.R", encoding = "UTF-8")
assert_packages(c(MBA_PACKAGES, "fim4r", "visNetwork", "curl", "httpuv", "renv", "testthat"))
if (!nzchar(Sys.getenv("RENV_PATHS_ROOT"))) Sys.setenv(RENV_PATHS_ROOT = mba_path(".runtime", "renv"))
Sys.setenv(RENV_CONFIG_CONSENT = "TRUE")
options(repos = c(CRAN = Sys.getenv("MBA_CRAN", "https://cloud.r-project.org")))
lock <- renv::lockfile_create(libpaths = .libPaths(), packages = c(MBA_PACKAGES, "fim4r", "visNetwork", "curl", "httpuv", "renv", "testthat"),
                             project = MBA_ROOT, prompt = FALSE, force = TRUE)
# Retain the source metadata used by restore, independent of the host's author-name encoding.
fields <- c("Package", "Version", "Source", "Repository", "Hash", "Requirements", "RemoteType", "RemoteUrl")
lock$Packages <- lapply(lock$Packages, function(package) {
  record <- package[intersect(fields, names(package))]
  if (length(record$Requirements)) record$Requirements <- I(record$Requirements)
  if (identical(record$Source, "Repository") && is.null(record$Repository)) record$Repository <- "CRAN"
  record
})
lock$Packages$fim4r <- list(Package = "fim4r", Version = as.character(utils::packageVersion("fim4r")),
                            Source = "URL", RemoteType = "url", RemoteUrl = MBA_FIM_URL)
lock$renv <- list(Version = as.character(utils::packageVersion("renv")))
path <- mba_path("renv.lock")
write_json(unclass(lock), path)
stopifnot(all(c(MBA_PACKAGES, "fim4r", "visNetwork", "testthat", "renv") %in% names(renv::lockfile_read(path)$Packages)))
cat("Verified lockfile at ", path, "\n", sep = "")
