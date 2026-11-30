iq_test_modules <- function(...) {
  env <- new.env(parent = globalenv())
  for (name in c("shell", "shared", ...))
    sys.source(mba_path("modules", paste0(name, ".R")), envir = env)
  env
}

test_that("network edges preserve complete rule antecedents and consequents", {
  ui <- iq_test_modules("retail")
  rules <- data.table::data.table(lhs = c("A", "A|B", "A"), rhs = c("B", "C", "B|C"),
    support = c(.3, .15, .15), confidence = c(.8, .5, .4), lift = c(2, 3, 1.5), count = c(30, 15, 15))
  catalog <- data.table::data.table(stock_code = c("A", "B", "C"), description = c("<A>", "B", "C"))
  freq <- data.table::data.table(stock_code = c("A", "B", "C"), count = c(50, 25, 12))
  graph <- ui$iq_graph_data(rules, catalog, freq)
  expect_equal(graph$edges[from == "A" & to == "B", .N], 1L)
  expect_setequal(graph$edges[to == "rule:2", from], c("A", "B"))
  expect_identical(graph$edges[from == "rule:2", to], "C")
  expect_setequal(graph$edges[from == "rule:3", to], c("B", "C"))
  expect_true(all(graph$edges$arrows == "to"))
  expect_match(graph$nodes[id == "A", title], "&lt;A&gt;", fixed = TRUE)
  expect_gt(graph$nodes[id == "A", size], graph$nodes[id == "C", size])
})

test_that("date slicing retains full matching baskets and includes the end day", {
  ui <- iq_test_modules("market_basket")
  lines <- data.table::data.table(invoice = c("1", "2", "2", "3"), stock_code = c("A", "A", "B", "B"),
    invoice_date = as.POSIXct(c("2010-01-01 00:00:00", "2010-01-02 22:55:00",
      "2010-01-02 22:55:00", "2010-01-03 00:00:00"), tz = "UTC"))
  tx <- sparse_transactions(lines, c("3", "2", "1"))
  selected <- ui$iq_date_baskets(tx, lines, as.Date(rep("2010-01-02", 2L)))
  expect_identical(arules::transactionInfo(selected)$transactionID, "2")
  expect_identical(arules::size(selected), 2L)
  expect_equal(length(ui$iq_date_baskets(tx, lines, as.Date(rep("2000-01-01", 2L)))), 0L)
})

test_that("the monitor reports observed progress and distinguishes unmeasured runs", {
  ui <- iq_test_modules("research_lab")
  log <- c("Preparing shared transaction inputs", "[1/5] Apriori | 25% dataset", "  success",
    "[2/5] ECLAT | 25% dataset")
  progress <- ui$iq_progress(log, 5, 3)
  expect_equal(progress$completed, 1)
  expect_equal(progress$planned, 5)
  expect_match(progress$current, "ECLAT")
  expect_equal(ui$iq_progress(c(log, "  timeout"), 5)$completed, 2)
  expect_match(ui$iq_progress("Using cached measured results", 5)$current, "cached")
})

test_that("compatible jobs compare paired summary rows and reject unlike settings", {
  ui <- iq_test_modules("system")
  settings <- list(fractions = 1, supports = .02, repetitions = 1)
  summary <- data.table::data.table(fraction = 1, support = .02, algorithm = "Apriori",
    successful = 1L, median_sec = .4, median_peak_mib = NA_real_)
  a <- list(data_id = "dataset", config = settings, summary = summary)
  b <- a
  b$summary <- data.table::copy(summary)
  b$summary[, median_sec := .3]
  result <- ui$iq_history_comparison(a, b)
  expect_equal(result$runtime_change_sec, -.1)
  expect_true(is.na(result$median_peak_mib_first))
  b$config$supports <- .01
  expect_error(ui$iq_history_comparison(a, b), "identical datasets")
})

test_that("verification labels incomplete and mismatched groups separately", {
  ui <- iq_test_modules("research_lab")
  rows <- data.table::data.table(fraction = c(1, 1, .5, .25), support = .02,
    algorithm = c("Apriori", "ECLAT", "ECLAT", "RElim"), repetition = 1,
    verification = c("Reference", "Match", "Discrepancy", "timeout"), fully_validated = c(TRUE, TRUE, FALSE, FALSE))
  result <- ui$iq_verification_groups(list(verification = list(table = rows)))
  expect_identical(result$status, c("Passed", "Failed", "Incomplete"))
})
test_that("moving a selected experiment preserves it and removes only its cache pointer", {
  ui <- iq_test_modules("system")
  temp <- tempfile("basketiq-history-")
  dir.create(temp)
  on.exit(unlink(temp, recursive = TRUE))
  ui$mba_path <- function(...) file.path(temp, ...)
  root <- file.path(temp, "results", "benchmarks", "research")
  folder <- make_dir(file.path(root, "fixture-job"))
  cache_root <- make_dir(file.path(root, "cache"))
  result <- file.path(folder, "result.rds")
  saveRDS(list(status = "success"), result)
  associated <- file.path(cache_root, "selected.rds")
  keep <- file.path(cache_root, "unrelated.rds")
  saveRDS(normalizePath(result, winslash = "/"), associated)
  saveRDS(file.path(root, "other-job", "result.rds"), keep)
  row <- list(path = result, kind = "benchmarks", mode = "research", id = "fixture-job")
  target <- ui$iq_archive_job(row)
  expect_false(file.exists(result))
  expect_identical(readRDS(file.path(target, "result.rds"))$status, "success")
  expect_false(file.exists(associated))
  expect_true(file.exists(keep))
})

test_that("benchmark filters use selected fractions, supports and repetitions", {
  ui <- iq_test_modules("research_lab")
  measured <- data.table::data.table(fraction = c(.25, 1, 1, 1), support = c(.01, .01, .02, .02),
    algorithm = c("Apriori", "Apriori", "ECLAT", "ECLAT"), repetition = c(1, 1, 1, 2))
  filtered <- ui$iq_filter_benchmark(measured, "1", "0.02", "ECLAT", "2")
  expect_equal(nrow(filtered), 1L)
  expect_identical(filtered$repetition, 2)
  expect_equal(nrow(ui$iq_filter_benchmark(measured, "all", "all")), 4L)
  expect_equal(nrow(ui$iq_filter_benchmark(measured, "0.25", "all")), 1L)
})
