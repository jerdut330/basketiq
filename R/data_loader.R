default_workbook <- function() mba_path("data", "raw", "online_retail_II.xlsx")

prepare_from_app <- function(path = NULL) {
  if (is.null(path)) path <- download_dataset()
  prepare_dataset(path)
}

check_workbook <- function(path) {
  if (!file.exists(path)) stop("Workbook not found: ", path, call. = FALSE)
  sheets <- readxl::excel_sheets(path)
  if (!all(MBA_SHEETS %in% sheets)) stop("Expected worksheets: ", paste(MBA_SHEETS, collapse = ", "), call. = FALSE)
  invisible(path)
}

download_dataset <- function(path = default_workbook()) {
  if (file.exists(path)) return(check_workbook(path))
  make_dir(dirname(path))
  temporary <- tempfile("uci-502-", tmpdir = dirname(path))
  dir.create(temporary)
  on.exit(unlink(temporary, recursive = TRUE), add = TRUE)
  archive <- file.path(temporary, "uci.zip")
  old_options <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old_options), add = TRUE)
  tryCatch({
    extracted <- tryCatch({
      if (utils::download.file(MBA_URL, archive, mode = "wb", method = "libcurl") != 0L) stop("ZIP download failed")
      filenames <- utils::unzip(archive, list = TRUE)$Name
      workbook <- grep("^[^/\\\\]+\\.xlsx$", filenames, value = TRUE, ignore.case = TRUE)
      if (length(workbook) != 1L) stop("Expected one workbook in the UCI archive")
      utils::unzip(archive, files = workbook, exdir = temporary)
      check_workbook(file.path(temporary, workbook))
    }, error = function(e) {
      message(conditionMessage(e), ". Retrying with the direct UCI workbook URL.")
      direct <- file.path(temporary, "online_retail_II.xlsx")
      if (utils::download.file(MBA_WORKBOOK_URL, direct, mode = "wb", method = "libcurl") != 0L) stop("Direct download failed")
      check_workbook(direct)
    })
    if (!file.rename(extracted, path) && !file.exists(path)) stop("Could not save the workbook")
    invisible(path)
  }, error = function(e) stop(conditionMessage(e), ". Download from ", MBA_SOURCE,
    " and place the extracted workbook at ", path, " or pass its path to prepare_dataset.R.", call. = FALSE))
}

normalize_headers <- function(x) {
  keys <- tolower(gsub("[^a-zA-Z0-9]", "", x))
  lookup <- c(invoice = "invoice", invoiceno = "invoice", stockcode = "stock_code", description = "description",
              quantity = "quantity", invoicedate = "invoice_date", unitprice = "price", price = "price",
              customerid = "customer_id", country = "country")
  unname(lookup[keys])
}

load_retail <- function(path = default_workbook()) {
  check_workbook(path)
  expected <- c("invoice", "stock_code", "description", "quantity", "invoice_date", "price", "customer_id", "country")
  parts <- lapply(names(MBA_SHEETS), function(period) {
    sheet <- MBA_SHEETS[[period]]
    headers <- normalize_headers(names(readxl::read_excel(path, sheet, n_max = 0)))
    if (!all(expected %in% headers) || anyDuplicated(headers[!is.na(headers)])) stop("Unexpected columns in ", sheet)
    types <- c(invoice = "text", stock_code = "text", description = "text", quantity = "numeric", invoice_date = "date",
               price = "numeric", customer_id = "text", country = "text")
    col_types <- ifelse(is.na(headers), "skip", unname(types[headers]))
    x <- data.table::as.data.table(readxl::read_excel(path, sheet, col_types = col_types, trim_ws = TRUE))
    data.table::setnames(x, headers[!is.na(headers)])
    x[, period := period]
    x
  })
  data.table::rbindlist(parts, use.names = TRUE)
}

date_bounds <- function(x) {
  valid <- x[!is.na(x)]
  if (!length(valid)) return(rep(NA_character_, 2L))
  format(range(valid), "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

raw_overview <- function(x, policy = MBA_CLEANING) {
  ids <- toupper(trimws(x$invoice))
  valid_ids <- ids[!is.na(ids) & nzchar(ids)]
  cancellation <- grepl(policy$cancellation, ids)
  dates <- date_bounds(x$invoice_date)
  list(lines = nrow(x), invoices = data.table::uniqueN(valid_ids), products = data.table::uniqueN(x$stock_code, na.rm = TRUE),
       customers = data.table::uniqueN(x$customer_id, na.rm = TRUE), countries = data.table::uniqueN(x$country, na.rm = TRUE),
       start = dates[[1L]], end = dates[[2L]], cancellation_rows = sum(cancellation),
       cancelled_invoices = data.table::uniqueN(ids[cancellation]), mean_lines = if (length(valid_ids)) mean(table(valid_ids)) else NA_real_)
}
