source("global.R", encoding = "UTF-8")
assert_packages("readxl")
cat(normalizePath(download_dataset(), winslash = "/"), "\n")
