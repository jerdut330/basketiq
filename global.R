MBA_ROOT <- normalizePath(getOption("mba.root", "."), winslash = "/", mustWork = TRUE)
local_library <- file.path(MBA_ROOT, ".runtime", "library")
if (dir.exists(local_library)) .libPaths(c(local_library, .libPaths()))
source(file.path(MBA_ROOT, "config", "settings.R"), local = TRUE, encoding = "UTF-8")
# Workers restore serialized data.tables before making their first table operation.
invisible(requireNamespace("data.table", quietly = TRUE))
for (file in c("utils", "data_loader", "preprocessing", "transformation", "mining_engine",
               "memory_monitor", "benchmarking", "rule_analysis", "presentation")) {
  source(file.path(MBA_ROOT, "R", paste0(file, ".R")), local = TRUE, encoding = "UTF-8")
}
