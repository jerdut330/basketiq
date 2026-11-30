# Synthetic unit-test fixtures only. They are never saved as research results.
fixture_transactions <- function() {
  baskets <- list(c("A", "B"), c("A", "B", "C"), c("A", "C"), "B", character())
  arules::transactions(baskets)
}

fixture_lines <- function() {
  data.table::data.table(
    invoice = c("100001", " 100001 ", "100002", "c100002", "100003", "100004", "100005", NA, "100006", "100007", "200001", "200001"),
    stock_code = c("10101a", "10101A", "10102", "10101A", "10101A", "10101A", "POST", "10101A", "10102", NA, "10102", "10102"),
    description = c(" Product   One ", "PRODUCT ONE", "Product two", "Product one", "Product one", "Product one", "POSTAGE",
                    "Product one", "  ", "Product one", "Product two", "Product two"),
    quantity = c(1, 2, 1, 1, 0, -2, 1, 1, 1, 1, 1, 1),
    invoice_date = as.POSIXct(c(rep("2009-12-01 07:45:00", 10L), rep("2010-12-01 08:30:00", 2L)), tz = "UTC"),
    price = 1, customer_id = c(NA_character_, rep("12345", 11L)), country = "United Kingdom",
    period = c(rep("training", 11L), "holdout"))
}
