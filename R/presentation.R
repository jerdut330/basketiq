mba_plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
    axis.title = ggplot2::element_text(colour = "#243c49"), legend.position = "bottom",
    plot.margin = ggplot2::margin(10, 12, 10, 10))
}

frequency_plot <- function(frequency) {
  x <- head(frequency, 12L)
  x[, product := paste0(substr(description, 1, 26), " [", stock_code, "]")]
  ggplot2::ggplot(x, ggplot2::aes(count, stats::reorder(product, count), text = paste(description, stock_code, sep = " \u00b7 "))) +
    ggplot2::geom_col(fill = "#08796b", width = .65) + ggplot2::labs(x = "Baskets containing product", y = NULL) + mba_plot_theme()
}

distribution_plot <- function(values, x_label, y_label, binwidth = NULL) {
  ggplot2::ggplot(data.frame(value = values), ggplot2::aes(value)) +
    ggplot2::geom_histogram(bins = if (is.null(binwidth)) 35 else NULL, binwidth = binwidth,
                           fill = "#168375", colour = "white", linewidth = .15) +
    ggplot2::labs(x = x_label, y = y_label) + mba_plot_theme()
}

benchmark_plot <- function(summary, metric, axis = "algorithm") {
  if (is.null(summary) || !nrow(summary)) return(NULL)
  label <- c(median_sec = "Median elapsed time (seconds)", median_peak_mib = "Median mining peak RSS (MiB)",
             itemset_count = "Frequent itemsets", matched_speedup = "Median matched speedup (\u00d7 Apriori)")[[metric]]
  x <- data.table::copy(summary[is.finite(get(metric))])
  if (!nrow(x)) return(NULL)
  x[, value := get(metric)]
  x[, `:=`(dataset = paste0(100 * fraction, "% of invoices"), threshold = paste0(100 * support, "% support"),
           algorithm = factor(algorithm, levels = unname(MBA_ALGORITHMS)))]
  if (axis == "algorithm") {
    gg <- ggplot2::ggplot(x, ggplot2::aes(algorithm, value, fill = algorithm)) +
      ggplot2::geom_col(width = .66, show.legend = FALSE) + ggplot2::scale_fill_manual(values = MBA_COLORS) +
      ggplot2::facet_wrap(ggplot2::vars(dataset, threshold)) + ggplot2::labs(x = "Algorithm", y = label)
  } else {
    x[, horizontal := if (axis == "size") fraction else support]
    gg <- ggplot2::ggplot(x, ggplot2::aes(horizontal, value, colour = algorithm, group = algorithm)) +
      ggplot2::geom_line(linewidth = .65) + ggplot2::geom_point(size = 2.2) + ggplot2::scale_color_manual(values = MBA_COLORS) +
      ggplot2::scale_x_continuous(labels = scales::label_percent(), trans = if (axis == "size") "identity" else "log10") +
      ggplot2::labs(x = if (axis == "size") "Fraction of valid invoices" else "Minimum support (log scale)", y = label, color = "Algorithm")
    gg <- if (axis == "size") gg + ggplot2::facet_wrap(ggplot2::vars(threshold)) else gg + ggplot2::facet_wrap(ggplot2::vars(dataset))
  }
  gg + mba_plot_theme()
}

rule_plot <- function(rules, type, max_rules = 20L) {
  if (is.null(rules) || !nrow(rules)) return(NULL)
  if (type == "scatter") {
    ggplot2::ggplot(rules, ggplot2::aes(support, confidence, colour = lift, text = rule)) +
      ggplot2::geom_point(alpha = .62) + ggplot2::scale_colour_viridis_c() +
      ggplot2::scale_x_continuous(labels = scales::label_percent()) + ggplot2::scale_y_continuous(labels = scales::label_percent()) +
      ggplot2::labs(x = "Support", y = "Confidence", colour = "Lift") + mba_plot_theme()
  } else {
    best <- head(rank_rules(rules), max_rules)
    ggplot2::ggplot(best, ggplot2::aes(lift, stats::reorder(rule, lift))) + ggplot2::geom_col(fill = "#08796b") +
      ggplot2::labs(x = "Lift", y = "StockCode rule") + mba_plot_theme()
  }
}

cooccurrence_plot <- function(tx, limit = 16L) {
  if (is.null(tx) || ncol(tx) < 2L) return(NULL)
  items <- names(head(sort(arules::itemFrequency(tx, type = "absolute"), decreasing = TRUE), limit))
  binary <- methods::as(tx[, items], "ngCMatrix")
  counts <- as.matrix(Matrix::tcrossprod(binary * 1))
  dimnames(counts) <- list(items, items)
  diag(counts) <- NA_real_
  long <- as.data.frame(as.table(counts), stringsAsFactors = FALSE)
  names(long) <- c("product_a", "product_b", "count")
  ggplot2::ggplot(long, ggplot2::aes(product_a, product_b, fill = count)) + ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_viridis_c(option = "cividis", na.value = "#e7eef0") +
    ggplot2::labs(x = "StockCode", y = "StockCode", fill = "Joint baskets") + mba_plot_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 55, hjust = 1))
}

holdout_plot <- function(validation, type) {
  if (is.null(validation) || !nrow(validation$table)) return(NULL)
  data <- validation$table
  if (type == "lift") {
    data <- data[is.finite(holdout_lift) & is.finite(training_lift)]
    if (!nrow(data)) return(NULL)
    ggplot2::ggplot(data, ggplot2::aes(training_lift, holdout_lift, colour = stability, text = rule)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#839097") +
      ggplot2::geom_point(alpha = .65) + ggplot2::scale_colour_manual(values = c(Stable = "#047857", Unstable = "#9b4e0e")) +
      ggplot2::labs(x = "Training lift", y = "Hold-out lift", colour = "Status") + mba_plot_theme()
  } else {
    distribution <- data[, .(rules = .N), by = .(status = ifelse(startsWith(stability, "Unevaluable"), "Unevaluable", stability))]
    ggplot2::ggplot(distribution, ggplot2::aes(status, rules, fill = status)) + ggplot2::geom_col(width = .6) +
      ggplot2::scale_fill_manual(values = c(Stable = "#047857", Unstable = "#9b4e0e", Unevaluable = "#634d86")) +
      ggplot2::labs(x = "Hold-out status", y = "Frozen rules", fill = "Status") + mba_plot_theme()
  }
}

algorithm_findings <- function(benchmark) {
  if (is.null(benchmark)) return(list(winners = data.table::data.table(), advice = data.table::data.table()))
  verified <- benchmark$verification$configurations[fully_validated == TRUE, .(fraction, support)]
  eligible <- benchmark$summary[verified, on = .(fraction, support), nomatch = 0L][is.finite(median_sec) & median_sec > 0]
  if (!nrow(eligible)) return(list(winners = eligible, advice = data.table::data.table()))
  winners <- eligible[, .(fastest = paste(algorithm[median_sec == min(median_sec)], collapse = ", "), seconds = min(median_sec),
                         apriori_seconds = median_sec[match("apriori", method)],
                         smallest_peak = if (all(peak_observations == planned)) min(median_peak_mib) else NA_real_,
                         lowest_peak_algorithm = if (all(peak_observations == planned)) paste(algorithm[median_peak_mib == min(median_peak_mib)], collapse = ", ") else NA_character_),
                     by = .(fraction, support)]
  conditions <- list("Smallest tested dataset" = eligible[fraction == min(fraction)],
                     "Largest tested dataset" = eligible[fraction == max(fraction)],
                     "Highest tested support" = eligible[support == max(support)],
                     "Lowest tested support" = eligible[support == min(support)],
                     "Memory-constrained hardware" = eligible[, if (.N == length(MBA_ALGORITHMS) && all(peak_observations == planned)) .SD,
                                                              by = .(fraction, support)])
  advice <- data.table::rbindlist(lapply(names(conditions), function(name) {
    x <- conditions[[name]]
    if (!nrow(x)) return(NULL)
    metric <- if (name == "Memory-constrained hardware") "median_peak_mib" else "median_sec"
    x[, best := get(metric) == min(get(metric)), by = .(fraction, support)]
    counts <- x[best == TRUE, .(wins = .N), by = algorithm]
    data.table::data.table(scenario = name, algorithm = paste(counts[wins == max(wins), algorithm], collapse = ", "),
                           measure = if (metric == "median_sec") "Lowest median runtime" else "Lowest median mining peak RSS",
                           configurations = nrow(unique(x[, .(fraction, support)])), winning_configurations = max(counts$wins))
  }))
  list(winners = winners, advice = advice)
}

scalability_endpoints <- function(benchmark, axis = c("fraction", "support")) {
  axis <- match.arg(axis)
  verified <- benchmark$verification$configurations[fully_validated == TRUE, .(fraction, support)]
  data <- benchmark$summary[verified, on = .(fraction, support), nomatch = 0L]
  if (!nrow(data)) return(data.table::data.table())
  fixed <- if (axis == "fraction") "support" else "fraction"
  data[, {
    index <- order(get(axis), decreasing = axis == "support")
    first <- index[[1L]]
    last <- tail(index, 1L)
    if (.N > 1L) list(from = get(axis)[first], to = get(axis)[last], runtime_multiple = median_sec[last] / median_sec[first],
                     itemset_multiple = itemset_count[last] / itemset_count[first],
                     mining_peak_change_mib = median_peak_mib[last] - median_peak_mib[first])
  }, by = c(fixed, "algorithm")]
}

research_report <- function(path, dataset, benchmark, validation, rules = empty_rules()) {
  fmt <- function(x) paste(capture.output(print(as.data.frame(x), row.names = FALSE)), collapse = "\n")
  findings <- algorithm_findings(benchmark)
  data_note <- if (is.null(dataset)) "Prepared dataset unavailable." else sprintf("Workbook SHA-256 `%s`. %s lines; %s cleaned transactions; %s products.",
    dataset$checksum, format(dataset$overview$lines, big.mark = ","), format(dataset$transaction_count, big.mark = ","), format(dataset$product_count, big.mark = ","))
  validation_note <- if (is.null(validation)) "Hold-out evaluation unavailable." else sprintf("%d of %d frozen rules were stable (%s).", validation$stable,
     validation$total, if (is.finite(validation$rate)) sprintf("%.1f%%", 100 * validation$rate) else "rate unavailable")
  size_changes <- if (!is.null(benchmark)) scalability_endpoints(benchmark, "fraction")
  support_changes <- if (!is.null(benchmark)) scalability_endpoints(benchmark, "support")
  change_note <- function(table, subject) {
    if (is.null(table) || !nrow(table)) return(character())
    changes <- table$runtime_multiple[is.finite(table$runtime_multiple)]
    if (length(changes)) sprintf("Median runtime increased in %d of %d matched comparisons when %s.",
                                 sum(changes > 1), length(changes), subject)
  }
  eligible <- if (is.null(benchmark)) NULL else benchmark$runs[benchmark$verification$configurations[fully_validated == TRUE],
                                                                     on = .(fraction, support), nomatch = 0L]
  faster <- if (is.null(eligible)) NA_real_ else suppressWarnings(max(eligible[method != "apriori" & is.finite(speedup), speedup], na.rm = TRUE))
  targets <- if (is.null(benchmark)) "Benchmark evidence unavailable." else c(
    if (is.finite(faster) && faster > 1) sprintf("The largest observed matched speedup was %.2f\u00d7 in a validated configuration.", faster) else
      "No comparison run was observed to exceed Apriori's matched elapsed time performance.",
    sprintf("%d of %d configurations passed the complete itemset and count checks.", sum(benchmark$verification$configurations$fully_validated), nrow(benchmark$verification$configurations)))
  if (!is.null(validation)) targets <- c(targets, sprintf("%d frozen rules were stable with training and hold-out lift both above 1.",
    nrow(validation$table[stability == "Stable" & training_lift > 1 & holdout_lift > 1])))
  sections <- c(paste0("# ", MBA_TITLE), "", format(Sys.Date(), "%Y-%m-%d"), "", "## Data and scope", "", data_note,
    "", paste0("Chen (2012). [Online Retail II](", MBA_SOURCE, "). UCI Machine Learning Repository. CC BY 4.0."),
    "", "## Research targets", "", targets, "", "## Benchmark and correctness", "",
    if (is.null(benchmark)) "No benchmark has been selected." else c(
      sprintf("Mode `%s`. Bounded itemset lengths %s\u2013%s. Requested repetitions %s. Mining threads %s.", benchmark$config$mode,
              benchmark$config$min_length, benchmark$config$max_length, benchmark$config$repetitions, benchmark$hardware$mining_threads),
      sprintf("%d of %d planned runs succeeded. %d successful runs had an attributable mining-window peak.",
              sum(benchmark$runs$status == "success"), nrow(benchmark$runs), sum(is.finite(benchmark$runs$peak_mib))),
      "", "### Fastest algorithms by fully validated configuration", "", "```text", fmt(findings$winners), "```", "",
      "### Runtime, memory, itemsets and matched speedup by configuration", "", "```text", fmt(benchmark$summary), "```", "",
      "### Scalability across dataset fractions at fixed support", "", change_note(size_changes, "the invoice fraction increased"),
      "", "```text", fmt(size_changes), "```", "",
      "### Scalability across support thresholds at fixed dataset fraction", "", change_note(support_changes, "minimum support decreased"),
      "", "```text", fmt(support_changes), "```", "",
      "### Algorithm guidance from completed comparisons", "", "```text", fmt(findings$advice), "```"),
    "", "## Strongest selected rules", "", "```text", fmt(head(rules[, .(rule, support, confidence, lift, count)], 12L)), "```",
    "", "## Temporal hold-out", "", validation_note,
    if (!is.null(validation)) c("", "```text", fmt(validation$table[, .N, by = stability]), "```"),
    "", "## Retail applications", "",
    if (is.null(dataset) || !nrow(rules)) "Bundle and cross-selling evidence unavailable for this selection." else c(
      "Candidate bundles, related-product placements and inventory coordination opportunities based on joint purchases.",
      "```text", fmt(business_insights(with_stability(rules, validation), dataset$catalog, limit = 6L)[, .(products, count, lift, stability)]), "```"),
    "", "## Interpretation", "", "Measured wall-clock time includes the common interface conversion and native result construction. Short runs are sensitive to timer resolution and host load.",
    "The OS may report an unavailable mining peak if the worker's earlier high-water mark cannot be separated from the mining interval.",
    "Runtime and peak memory should be read across dataset fractions and thresholds in the summary. The results apply to this machine and these bounded mining settings.",
    "Rules describe co-purchase associations. Test suggested promotions before evaluating any causal impact.")
  writeLines(enc2utf8(sections), path, useBytes = TRUE)
  invisible(path)
}
