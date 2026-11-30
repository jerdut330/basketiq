split_keys <- function(keys) strsplit(keys, "|", fixed = TRUE)

rule_metrics <- function(joint, lhs, rhs, n) {
  one_number(n, "Transaction count", 1, .Machine$integer.max, integer = TRUE)
  support <- joint / n
  lhs_support <- lhs / n
  rhs_support <- rhs / n
  confidence <- ifelse(lhs > 0, joint / lhs, NA_real_)
  lift <- ifelse(rhs > 0 & lhs > 0, confidence / rhs_support, NA_real_)
  conviction <- (1 - rhs_support) / (1 - confidence)
  conviction[is.nan(conviction)] <- NA_real_
  data.table::data.table(count = as.integer(joint), lhs_count = as.integer(lhs), rhs_count = as.integer(rhs),
                         support, confidence, lift, leverage = support - lhs_support * rhs_support, conviction)
}

absolute_support <- function(keys, tx) {
  if (!length(keys)) return(integer())
  sets <- split_keys(keys)
  known <- vapply(sets, function(items) all(items %in% arules::itemLabels(tx)), logical(1))
  result <- integer(length(keys))
  if (any(known)) {
    encoded <- arules::encode(sets[known], itemLabels = arules::itemLabels(tx))
    result[known] <- arules::support(encoded, tx, type = "absolute", method = "ptree")
  }
  stats::setNames(result, keys)
}

empty_rules <- function() {
  cbind(data.table::data.table(rule = character(), lhs = character(), rhs = character(), itemset = character(),
                              length = integer(), lhs_size = integer(), rhs_size = integer()),
        rule_metrics(numeric(), numeric(), numeric(), 1L))
}

as_arules <- function(table, labels = NULL) {
  lhs <- split_keys(table$lhs)
  rhs <- split_keys(table$rhs)
  if (is.null(labels)) labels <- sort(unique(c(unlist(lhs), unlist(rhs))), method = "radix")
  labels <- as.character(labels)
  quality <- as.data.frame(table[, .(support, confidence, lift, leverage, conviction, count)])
  arules::rules(rhs = rhs, lhs = lhs, itemLabels = labels, quality = quality)
}

generate_rules <- function(itemsets, tx, confidence = 0.3, max_length = 4L) {
  confidence_floor <- one_number(confidence, "Minimum confidence", 0, 1)
  eligible <- itemsets[size >= 2L & size <= max_length]
  if (!nrow(eligible)) return(empty_rules())
  labels <- arules::itemLabels(tx)
  items <- split_keys(eligible$itemset)
  # Enumerate all disjoint nonempty sides, including multi-item consequents.
  sides <- lapply(seq_along(items), function(i) {
    set <- items[[i]]
    indices <- seq_along(set)
    rhs_indices <- unlist(lapply(head(indices, -1L), function(size) utils::combn(indices, size, simplify = FALSE)), recursive = FALSE)
    data.table::data.table(itemset = eligible$itemset[[i]], count = eligible$count[[i]],
      lhs = vapply(rhs_indices, function(j) key_for(set[-j]), character(1)), rhs = vapply(rhs_indices, function(j) key_for(set[j]), character(1)),
      length = length(set), rhs_size = lengths(rhs_indices))
  })
  sides <- data.table::rbindlist(sides)
  sides[, `:=`(lhs_size = length - rhs_size, rule = paste(lhs, "\u2192", rhs))]
  needed <- unique(c(sides$lhs, sides$rhs))
  existing <- stats::setNames(itemsets$count, itemsets$itemset)
  counts <- stats::setNames(unname(existing[needed]), needed)
  unknown <- needed[is.na(counts)]
  counts[unknown] <- absolute_support(unknown, tx)
  metrics <- rule_metrics(sides$count, counts[sides$lhs], counts[sides$rhs], length(tx))
  sides[, count := NULL]
  result <- cbind(sides, metrics)[confidence >= confidence_floor]
  data.table::setcolorder(result, names(empty_rules()))
  if (nrow(result)) {
    rules <- as_arules(result, labels)
    # Decode the canonical arules representation used by the explorer and network.
    result[, `:=`(lhs = vapply(arules::LIST(arules::lhs(rules)), key_for, character(1)),
                  rhs = vapply(arules::LIST(arules::rhs(rules)), key_for, character(1)))]
  }
  rank_rules(result)
}

rank_rules <- function(rules, sort_by = "lift") {
  allowed <- c("lift", "support", "confidence", "count", "leverage", "conviction")
  stopifnot(sort_by %in% allowed)
  cols <- unique(c(sort_by, "lift", "support", "confidence", "count", "rule"))
  result <- data.table::copy(rules)
  data.table::setorderv(result, cols, ifelse(cols == "rule", 1L, -1L), na.last = TRUE)
  result
}

filter_rules <- function(rules, filters = MBA_DEFAULT_RULES, lhs = character(), rhs = character(), sort_by = "lift") {
  f <- utils::modifyList(MBA_DEFAULT_RULES, filters)
  output <- rules[support >= f$support & confidence >= f$confidence & lift > f$lift & count >= f$count &
                    length >= f$min_length & length <= f$max_length & (!f$single_rhs | rhs_size == 1L)]
  if (length(lhs)) output <- output[vapply(split_keys(output$lhs), function(x) all(lhs %in% x), logical(1))]
  if (length(rhs)) output <- output[vapply(split_keys(output$rhs), function(x) all(rhs %in% x), logical(1))]
  if (isTRUE(f$redundant) && nrow(output)) output <- output[!arules::is.redundant(as_arules(output), measure = "confidence")]
  rank_rules(output, sort_by)
}

holdout_metrics <- function(rules, tx, stability = MBA_DEFAULT_STABILITY) {
  criteria <- utils::modifyList(MBA_DEFAULT_STABILITY, stability)
  one_number(criteria$support, "Hold-out support", 0, 1)
  one_number(criteria$confidence, "Hold-out confidence", 0, 1)
  one_number(criteria$lift, "Hold-out lift floor", 0)
  counts <- absolute_support(unique(c(rules$lhs, rules$rhs, rules$itemset)), tx)
  scores <- rule_metrics(counts[rules$itemset], counts[rules$lhs], counts[rules$rhs], length(tx))
  train <- data.table::copy(rules)
  data.table::setnames(train, names(scores), paste0("training_", names(scores)))
  data.table::setnames(scores, paste0("holdout_", names(scores)))
  output <- cbind(train, scores)
  output[, stability := data.table::fcase(
    holdout_lhs_count == 0L & holdout_rhs_count == 0L, "Unevaluable: both sides absent",
    holdout_lhs_count == 0L, "Unevaluable: antecedent absent",
    holdout_rhs_count == 0L, "Unevaluable: consequent absent",
    holdout_support >= criteria$support & holdout_confidence >= criteria$confidence & holdout_lift > criteria$lift, "Stable",
    default = "Unstable")]
  for (metric in c("support", "confidence", "lift", "leverage", "conviction")) {
    change <- output[[paste0("holdout_", metric)]] - output[[paste0("training_", metric)]]
    change[is.nan(change)] <- NA_real_
    output[, (paste0("delta_", metric)) := change]
  }
  stable <- sum(output$stability == "Stable")
  list(table = output, stable = stable, total = nrow(output), rate = if (nrow(output)) stable / nrow(output) else NA_real_, criteria = criteria)
}

run_holdout <- function(data_path, config, rule_filters, stability, directory, cancel_file = file.path(directory, "cancel"), force = FALSE) {
  make_dir(directory)
  data <- readRDS(data_path)
  training <- list(id = paste0(data$id, "-training"), checksum = data$checksum, lines = data$lines[period == "training"])
  train_path <- mba_path("data", "transactions", paste0(training$id, "-lines.rds"))
  publish_rds(training, train_path)
  config$fractions <- 1
  config$supports <- config$supports[[1L]]
  config$algorithms <- names(MBA_ALGORITHMS)
  benchmark_path <- run_benchmark(train_path, config, file.path(directory, "discovery"), cancel_file, force)
  benchmark <- readRDS(benchmark_path)
  analysis <- benchmark$analysis[[config_key(1, config$supports)]]
  if (is.null(analysis) || file.exists(cancel_file)) stop("Training discovery did not fully validate. See the discovery logs.")
  rules <- filter_rules(analysis$rules, rule_filters)
  write_csv(rules, file.path(directory, "frozen-rules.csv"))
  message("Evaluating ", nrow(rules), " frozen rules on the second worksheet")
  holdout <- data$lines[period == "holdout"]
  ids <- sort(unique(holdout$invoice), method = "radix")
  training_labels <- arules::itemLabels(readRDS(analysis$path))
  tx <- sparse_transactions(holdout, ids, training_labels)
  result <- holdout_metrics(rules, tx, stability)
  result$training_rules <- rules
  result$training_stats <- analysis$stats
  result$holdout_stats <- transaction_stats(tx)
  result$dates <- data$dates
  result$rule_filters <- rule_filters
  result$support <- config$supports
  result$mode <- config$mode
  result$data_id <- data$id
  result$discovery <- benchmark_path
  write_csv(result$table, file.path(directory, "stability.csv"))
  write_json(result[setdiff(names(result), c("table", "training_rules"))], file.path(directory, "metadata.json"))
  publish_rds(result, file.path(directory, "result.rds"))
}

with_stability <- function(rules, validation = NULL) {
  result <- data.table::copy(rules)
  result[, stability := "No hold-out result"]
  if (!is.null(validation) && nrow(validation$table)) {
    result[validation$table, on = "rule", stability := i.stability]
  }
  result
}

product_recommendations <- function(rules, selected, catalog, mode = c("single", "basket"), limit = Inf) {
  mode <- match.arg(mode)
  selected <- unique(selected)
  eligible <- rules[rhs_size == 1L & !rhs %in% selected]
  if (!length(selected) || (mode == "single" && length(selected) != 1L)) eligible <- eligible[0]
  if (mode == "single") {
    eligible <- eligible[lhs_size == 1L & lhs %in% selected]
  } else {
    eligible <- eligible[vapply(split_keys(eligible$lhs), function(x) all(x %in% selected), logical(1))]
  }
  eligible <- rank_rules(eligible)
  eligible <- eligible[!duplicated(rhs)]
  if (is.finite(limit)) eligible <- head(eligible, limit)
  names_by_code <- stats::setNames(catalog$description, catalog$stock_code)
  describe <- function(ids) paste(ifelse(is.na(names_by_code[ids]), ids, names_by_code[ids]), collapse = " + ")
  eligible[, `:=`(product = unname(names_by_code[rhs]), stock_code = rhs,
    evidence = if (.N) sprintf("%s also appeared in %.1f%% of observed baskets containing %s (%s supporting transactions).",
                       names_by_code[rhs], 100 * confidence, vapply(split_keys(lhs), describe, character(1)), count) else character())]
  eligible[, .(product, stock_code, support, confidence, lift, leverage, conviction, count, stability, rule, evidence)]
}

business_insights <- function(rules, catalog, limit = 30L) {
  rows <- rank_rules(rules)
  rows <- head(rows[!duplicated(itemset)], limit)
  names_by_code <- stats::setNames(catalog$description, catalog$stock_code)
  rows[, products := vapply(split_keys(itemset), function(ids) paste(names_by_code[ids], collapse = " + "), character(1))]
  rows[, `:=`(evidence = sprintf("%s joint purchases (%.2f%% of baskets). This direction has %.1f%% confidence and %.2f lift.",
                                  count, 100 * support, 100 * confidence, lift),
               opportunities = "Test a bundle or adjacent placement. Coordinate item availability.")]
  rows[, .(products, itemset, rule, count, support, confidence, lift, stability, evidence, opportunities)]
}
