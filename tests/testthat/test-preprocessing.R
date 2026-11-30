test_that("workbook aliases normalize without changing the data model", {
  expect_identical(normalize_headers(c("Invoice", "InvoiceNo", "StockCode", "Customer ID", "UnitPrice", "Extra")),
                   c("invoice", "invoice", "stock_code", "customer_id", "price", NA_character_))
  expect_error(check_workbook(tempfile(fileext = ".xlsx")), "Workbook not found")
})

test_that("cleaning reconciles mutually exclusive removals and preserves missing customers", {
  raw <- fixture_lines()
  result <- preprocess_retail(raw)
  expect_equal(result$report$removed, c(0, 0, 1, 1, 2, 2, 1, 1, 1))
  expect_equal(nrow(raw) - sum(result$report$removed), nrow(result$lines))
  expect_equal(result$lines$invoice, c("100001", "100002", "200001"))
  expect_equal(result$lines$stock_code, c("10101A", "10102", "10102"))
  expect_true(is.na(result$lines$customer_id[[1L]]))
  expect_equal(result$excluded_codes$stock_code, "POST")
  expect_equal(result$catalog$description, c("PRODUCT ONE", "PRODUCT TWO"))
  expect_equal(result$raw_overlapping_invoices, 1)
  expect_true(result$dates[period == "training", end_selected] < result$dates[period == "holdout", start_selected])
  expect_length(intersect(result$lines[period == "training", invoice], result$lines[period == "holdout", invoice]), 0L)
})

test_that("an invoice surviving in both periods fails the temporal audit", {
  raw <- fixture_lines()
  raw[period == "holdout", invoice := "100001"]
  expect_error(preprocess_retail(raw), "disjoint invoice IDs")
})

test_that("the installed UCI workbook loads both years and the published line total", {
  path <- default_workbook()
  skip_if_not(file.exists(path), "Official UCI workbook is absent")
  expect_identical(readxl::excel_sheets(path), unname(MBA_SHEETS))
  prepared <- prepared_path()
  if (is.null(prepared)) prepared <- prepare_dataset(path)
  data <- readRDS(prepared)
  expect_equal(data$overview$lines, 1067371)
  expect_equal(data$dates$invoice_lines_raw, c(525461, 541910))
  expect_equal(data$checksum, digest::digest(file = path, algo = "sha256"))
  expect_s3_class(data$lines$invoice_date, "POSIXct")
  expect_true(data$raw_missing_customer_kept > 0)
  expect_equal(sum(data$report$removed) + nrow(data$lines), data$overview$lines)
})
