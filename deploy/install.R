source("config/settings.R", encoding = "UTF-8")
library_path <- file.path(getwd(), ".runtime", "library")
dir.create(library_path, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(library_path, .libPaths()))
options(repos = c(CRAN = Sys.getenv("MBA_CRAN", "https://cloud.r-project.org")), timeout = 600)
utils::install.packages("renv", lib = library_path)

archive <- file.path("deploy", "vendor", "fim4r_1.8.tar.gz")
if (!file.exists(archive)) {
  archive <- tempfile(fileext = ".tar.gz")
  if (utils::download.file(MBA_FIM_URL, archive, mode = "wb") != 0L)
    stop("Could not download the fim4r source archive.")
}
expected <- "ff788c43ed1d73fadffd45f9156f3be5a12537f6d27cddc811b2e79ce4e025e9"
actual <- sub(" .*", "", system2("sha256sum", shQuote(archive), stdout = TRUE))
if (!identical(actual, expected)) stop("The fim4r source archive does not match the pinned 1.8 release.")
utils::install.packages(archive, lib = library_path, repos = NULL, type = "source")
renv::restore(project = getwd(), library = library_path, exclude = "fim4r", prompt = FALSE)

source("global.R", encoding = "UTF-8")
assert_packages(c(MBA_PACKAGES, "visNetwork", "fim4r"))
stopifnot(as.character(utils::packageVersion("fim4r")) == "1.8")
invisible(lapply(names(MBA_ALGORITHMS), backend_method))

tx <- arules::transactions(list(c("A", "B"), c("A", "C"), c("A", "B"), "B"))
reference <- mine_itemsets(tx, "apriori", 0.5)$itemsets
stopifnot(identical(reference$itemset, c("A", "A|B", "B")), identical(reference$count, c(3L, 2L, 3L)))
for (method in names(MBA_ALGORITHMS)) {
  candidate <- mine_itemsets(tx, method, 0.5)$itemsets
  stopifnot(compare_itemsets(reference, candidate)$support_consistent)
}
