canonical_catalog <- function(lines) {
  counts <- lines[, .N, by = .(stock_code, description)]
  data.table::setorder(counts, stock_code, -N, description)
  counts[!duplicated(stock_code), .(stock_code, description)]
}

preprocess_retail <- function(raw, policy = MBA_CLEANING) {
  lines <- data.table::copy(raw)
  lines[, `:=`(invoice = toupper(trimws(invoice)), stock_code = toupper(trimws(stock_code)),
               description = toupper(gsub("[[:space:]]+", " ", trimws(description))))]
  stages <- list()
  remove <- function(name, bad) {
    stopifnot(length(bad) == nrow(lines), !anyNA(bad))
    stages[[length(stages) + 1L]] <<- data.table::data.table(step = name, removed = sum(bad), remaining = nrow(lines) - sum(bad))
    lines <<- lines[!bad]
  }
  remove("Original invoice lines", rep(FALSE, nrow(lines)))
  source_dates <- raw[, c(as.list(stats::setNames(date_bounds(invoice_date), c("start", "end"))), list(invoice_lines = .N)), by = period]
  raw_invoice <- lines$invoice
  raw_overlap <- intersect(unique(raw_invoice[raw$period == "training" & grepl(policy$invoice, raw_invoice)]),
                           unique(raw_invoice[raw$period == "holdout" & grepl(policy$invoice, raw_invoice)]))
  cutoff <- as.POSIXct(policy$split_at, tz = "UTC")
  if (is.na(cutoff)) stop("The temporal boundary must be a valid timestamp.")
  remove("Missing invoice timestamp", is.na(lines$invoice_date))
  remove("Outside worksheet's exclusive date window", (lines$period == "training" & lines$invoice_date >= cutoff) |
           (lines$period == "holdout" & lines$invoice_date < cutoff))
  dates <- lines[, c(as.list(stats::setNames(date_bounds(invoice_date), c("start", "end"))), list(invoice_lines = .N)), by = period]
  remove("Cancellation prefix", grepl(policy$cancellation, lines$invoice))
  remove("Invalid quantity", !is.finite(lines$quantity) | lines$quantity <= 0)
  remove("Invalid identifiers", !grepl(policy$invoice, lines$invoice) | !grepl(policy$product, lines$stock_code))
  administrative <- lines$stock_code %in% policy$nonproduct | !grepl(policy$merchandise, lines$stock_code) |
    grepl(policy$administrative_description, lines$description)
  codes <- lines[administrative, .(rows = .N, example_description = description[1L]), by = .(period, stock_code)]
  data.table::setorder(codes, period, -rows, stock_code)
  remove("Non-merchandise", administrative)
  remove("Missing description", is.na(lines$description) | !nzchar(lines$description))
  catalog <- canonical_catalog(lines)
  period_catalogs <- lapply(names(MBA_SHEETS), function(p) canonical_catalog(lines[period == p]))
  names(period_catalogs) <- names(MBA_SHEETS)
  remove("Duplicate invoice-product entries", duplicated(lines, by = c("period", "invoice", "stock_code")))
  report <- data.table::rbindlist(stages)
  overlap <- intersect(unique(lines[period == "training", invoice]), unique(lines[period == "holdout", invoice]))
  train_end <- dates[period == "training", end]
  test_start <- dates[period == "holdout", start]
  if (length(overlap) || length(train_end) != 1L || length(test_start) != 1L ||
      is.na(train_end) || is.na(test_start) || train_end >= test_start) {
    stop("Training and hold-out must have disjoint invoice IDs and non-overlapping dates.", call. = FALSE)
  }
  dates <- merge(source_dates, dates, by = "period", suffixes = c("_raw", "_selected"), sort = FALSE)
  list(lines = lines, report = report, catalog = catalog, period_catalogs = period_catalogs, excluded_codes = codes, dates = dates,
       missing = data.table::data.table(field = names(raw), missing = vapply(raw, function(x) {
         if (is.character(x)) sum(is.na(x) | !nzchar(x)) else sum(is.na(x))
       }, integer(1))),
       overview = raw_overview(raw, policy), raw_preview = head(raw, 500L),
       raw_baskets = raw[grepl(policy$invoice, invoice), .(size = data.table::uniqueN(stock_code, na.rm = TRUE)), by = .(period, invoice)]$size,
       countries = raw[!is.na(country), .(invoice_lines = .N, invoices = data.table::uniqueN(invoice, na.rm = TRUE)), by = country][order(-invoice_lines)],
       raw_missing_customer_kept = lines[is.na(customer_id), .N], raw_overlapping_invoices = length(raw_overlap))
}

prepare_dataset <- function(workbook = default_workbook(), policy = MBA_CLEANING) {
  check_workbook(workbook)
  checksum <- digest::digest(file = workbook, algo = "sha256")
  source_versions <- tools::md5sum(mba_path("R", c("data_loader.R", "preprocessing.R")))
  id <- digest::digest(list(checksum, policy, unname(source_versions)), algo = "sha256")
  path <- mba_path("data", "processed", paste0(id, ".rds"))
  if (file.exists(path)) return(path)
  data <- preprocess_retail(load_retail(workbook), policy)
  data$id <- id
  data$checksum <- checksum
  data$source <- MBA_SOURCE
  data$policy <- policy
  data$transaction_count <- data.table::uniqueN(data$lines$invoice)
  data$product_count <- nrow(data$catalog)
  data$basket_sizes <- data$lines[, .N, by = invoice]$N
  data$frequency <- data$lines[, .(count = .N, support = .N / data$transaction_count), by = stock_code][order(-count, stock_code)]
  data$frequency <- data$catalog[data$frequency, on = "stock_code"]
  make_dir(dirname(path))
  write_csv(data$report, sub("\\.rds$", "-cleaning.csv", path))
  write_csv(data$excluded_codes, sub("\\.rds$", "-excluded-codes.csv", path))
  write_json(list(source = data$source, sha256 = checksum, raw = data$overview, periods = data$dates,
                  raw_overlapping_invoices = data$raw_overlapping_invoices,
                  final_rows = nrow(data$lines), final_transactions = data$transaction_count,
                  final_products = data$product_count, policy = policy), sub("\\.rds$", ".json", path))
  publish_rds(data, path)
}

prepared_path <- function() {
  dir <- mba_path("data", "processed")
  files <- list.files(dir, "^[a-f0-9]{64}\\.rds$", full.names = TRUE)
  if (length(files)) files[which.max(file.mtime(files))] else NULL
}
