minimum_count <- function(support, n) {
  one_number(support, "Minimum support", .Machine$double.xmin, 1)
  one_number(n, "Transaction count", 1, .Machine$integer.max, integer = TRUE)
  exact <- support * n
  as.integer(max(1, ceiling(exact - 4 * .Machine$double.eps * max(1, exact))))
}

nested_invoices <- function(ids, fractions, seed, limit = length(ids)) {
  ids <- sort(unique(ids), method = "radix")
  if (!length(ids)) stop("No valid invoices available.", call. = FALSE)
  if (!length(fractions) || any(!is.finite(fractions) | fractions <= 0 | fractions > 1)) stop("Dataset fractions must be in (0, 1].")
  ids <- with_fixed_seed(seed, sample(ids, size = length(ids), replace = FALSE))
  ids <- head(ids, limit)
  stats::setNames(lapply(fractions, function(f) head(ids, max(1L, floor(length(ids) * f)))), as.character(fractions))
}

sparse_transactions <- function(lines, invoice_ids, universe = sort(unique(lines$stock_code), method = "radix")) {
  assert_packages("arules")
  rows <- match(lines$invoice, invoice_ids)
  cols <- match(lines$stock_code, universe)
  keep <- !is.na(rows) & !is.na(cols)
  # arules stores its sparse matrix as items by baskets internally.
  matrix <- Matrix::sparseMatrix(i = cols[keep], j = rows[keep], dims = c(length(universe), length(invoice_ids)))
  methods::new("transactions", data = matrix, itemInfo = data.frame(labels = universe),
               itemsetInfo = data.frame(transactionID = invoice_ids))
}

transaction_stats <- function(tx) {
  sizes <- arules::size(tx)
  list(transactions = length(tx), items = ncol(tx), average = mean(sizes), median = stats::median(sizes),
       maximum = max(c(0L, sizes)), density = if (ncol(tx)) mean(sizes) / ncol(tx) else 0,
       empty = sum(sizes == 0L))
}

safe_universe <- function(lines, invoice_sets, supports, rare_count) {
  # Every subset count is bounded by the count in the largest nested sample.
  selected <- invoice_sets[[which.max(lengths(invoice_sets))]]
  bound <- min(vapply(lengths(invoice_sets), function(n) minimum_count(min(supports), n), integer(1)))
  effective <- min(rare_count, bound)
  frequency <- lines[invoice %in% selected, .N, by = stock_code]
  list(items = sort(frequency[N >= effective, stock_code], method = "radix"), requested = rare_count, effective = effective, safe_max = bound)
}

transaction_inputs <- function(data, configuration) {
  config <- configuration
  lines <- data$lines
  limit <- if (config$mode == "development") config$dev_invoices else Inf
  invoices <- nested_invoices(lines$invoice, config$fractions, config$seed, limit)
  universe <- safe_universe(lines, invoices, config$supports, config$rare_count)
  paths <- vapply(invoices, function(ids) {
    key <- digest::digest(list(data$id, ids, universe$items, body(sparse_transactions)), algo = "sha256")
    output <- mba_path("data", "transactions", paste0(key, ".rds"))
    if (!file.exists(output)) publish_rds(sparse_transactions(lines, ids, universe$items), output)
    output
  }, character(1))
  list(paths = paths, universe = universe, counts = lengths(invoices))
}
