MBA_TITLE <- "Association Rule Mining Algorithms for Market Basket Analysis"
MBA_URL <- "https://archive.ics.uci.edu/static/public/502/online+retail+ii.zip"
MBA_WORKBOOK_URL <- "https://archive.ics.uci.edu/ml/machine-learning-databases/00502/online_retail_II.xlsx"
MBA_SOURCE <- "https://doi.org/10.24432/C5CG6D"
MBA_FIM_URL <- "https://mhahsler.github.io/arules/docs/fim4r/fim4r_latest.tar.gz"
MBA_SHEETS <- c(training = "Year 2009-2010", holdout = "Year 2010-2011")
MBA_ALGORITHMS <- c(apriori = "Apriori", eclat = "ECLAT", fpgrowth = "FP-Growth", relim = "RElim", sam = "SaM")
MBA_COLORS <- stats::setNames(c("#64748B", "#2563EB", "#10B981", "#F59E0B", "#8B5CF6"), unname(MBA_ALGORITHMS))
MBA_PACKAGES <- c("arules", "arulesViz", "bslib", "callr", "data.table", "digest", "dplyr", "DT", "ggplot2",
                  "jsonlite", "Matrix", "plotly", "ps", "readxl", "scales", "shiny", "yaml")
MBA_CLEANING <- list(cancellation = "^C", invoice = "^[0-9]{6}$",
                     split_at = "2010-12-01 00:00:00",
                     product = "^[A-Z0-9][A-Z0-9._-]*$",
                     merchandise = "^([0-9]{5}[A-Z0-9]*|DCGS[A-Z0-9]+|PADS)$",
                     nonproduct = c("POST", "DOT", "D", "M", "C2", "BANK CHARGES", "AMAZONFEE",
                                    "CRUK", "S", "B", "ADJUST", "ADJUST2", "TEST001", "TEST002", "SP1002"),
                     administrative_description = "^(POSTAGE|DOTCOM POSTAGE|DISCOUNT|MANUAL|BANK CHARGES|AMAZON FEE|SAMPLES?|ADJUSTMENT)$")
MBA_DEFAULT_RULES <- list(support = 0, confidence = 0.3, lift = 1, count = 1L, min_length = 2L,
                          max_length = 4L, single_rhs = TRUE, redundant = FALSE)
MBA_DEFAULT_STABILITY <- list(support = 0.005, confidence = 0.3, lift = 1)
