test_that("all five fim4r methods match manually verified frequent itemsets and counts", {
  tx <- fixture_transactions()
  expected <- data.table::data.table(itemset = c("A", "A|B", "A|C", "B", "C"), size = c(1L, 2L, 2L, 1L, 1L),
                                     count = c(3L, 2L, 2L, 3L, 2L), support = c(.6, .4, .4, .6, .4))
  pairs <- as.data.frame(expected)[expected$size == 2L, ]
  rownames(pairs) <- NULL
  for (method in names(MBA_ALGORITHMS)) {
    measured <- mine_itemsets(tx, method, .4, 1L, 3L)$itemsets
    expect_equal(as.data.frame(measured), as.data.frame(expected), info = method)
    expect_true(compare_itemsets(expected, measured)$support_consistent)
    expect_equal(as.data.frame(mine_itemsets(tx, method, .4, 2L, 2L)$itemsets), pairs)
    expect_equal(nrow(mine_itemsets(tx, method, 1)$itemsets), 0)
  }
  expect_error(mine_itemsets(tx, "other", .4), "Unknown mining algorithm")
  expect_error(mine_itemsets(tx, "sam", .4, 3, 2), "Maximum itemset length")
  zero <- sparse_transactions(data.table::data.table(invoice = "1", stock_code = "A"), c("1", "2"), character())
  expect_equal(nrow(mine_itemsets(zero, "sam", .5)$itemsets), 0L)
})

test_that("equivalence reports extra, missing and changed-count itemsets", {
  a <- data.table::data.table(itemset = c("A", "B"), count = c(3L, 2L))
  b <- data.table::data.table(itemset = c("A", "C"), count = c(2L, 2L))
  result <- compare_itemsets(a, b)
  expect_false(result$matches)
  expect_false(result$support_consistent)
  expect_equal(c(result$missing, result$additional, result$count_mismatches), c(1, 1, 1))
  expect_equal(result$differences$itemset, c("A", "B", "C"))
  expect_true(is.na(compare_itemsets(a, NULL)$matches))
})

test_that("a hung isolated worker is killed and recorded as a timeout", {
  worker <- callr::r_bg(function() Sys.sleep(20), supervise = TRUE)
  on.exit(if (worker$is_alive()) worker$kill())
  guarded <- guard_worker(worker, .05)
  expect_identical(guarded$status, "timeout")
  expect_false(worker$is_alive())
  expect_null(guarded$result)
})

test_that("a researcher-cancelled worker stops and has a distinct status", {
  worker <- callr::r_bg(function() Sys.sleep(20), supervise = TRUE)
  on.exit(if (worker$is_alive()) worker$kill())
  guarded <- guard_worker(worker, 10, cancelled = function() TRUE)
  expect_identical(guarded$status, "cancelled")
  expect_false(worker$is_alive())
})
