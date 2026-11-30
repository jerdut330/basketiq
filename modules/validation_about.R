IQ_HOLDOUT_COLORS <- c(Stable = "#059669", Unstable = "#D97706", Unevaluable = "#64748B")

iq_holdout_status <- function(x) ifelse(startsWith(x, "Unevaluable"), "Unevaluable", x)

iq_holdout_chart <- function(validation, kind) {
  if (!NROW(validation$table)) return(NULL)
  d <- data.table::copy(validation$table)
  d[, outcome := iq_holdout_status(stability)]
  if (kind == "distribution") {
    d <- d[, .(rules = .N), by = outcome]
    return(ggplot2::ggplot(d, ggplot2::aes(outcome, rules, fill = outcome)) +
      ggplot2::geom_col(width = .54) + ggplot2::scale_fill_manual(values = IQ_HOLDOUT_COLORS) +
      ggplot2::guides(fill = "none") + ggplot2::labs(x = NULL, y = "Frozen rules") + iq_chart_theme())
  }
  if (kind == "change") {
    changes <- data.table::rbindlist(lapply(c("support", "confidence"), function(metric) {
      data.table::data.table(outcome = d$outcome, metric = tools::toTitleCase(metric),
        change = 100 * d[[paste0("delta_", metric)]])
    }))
    if (!any(is.finite(changes$change))) return(NULL)
    return(ggplot2::ggplot(changes[is.finite(change)], ggplot2::aes(change, fill = outcome)) +
      ggplot2::geom_histogram(bins = 40, alpha = .78, position = "stack") +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#64748b") +
      ggplot2::facet_wrap(ggplot2::vars(metric), scales = "free_x") +
      ggplot2::scale_fill_manual(values = IQ_HOLDOUT_COLORS) + ggplot2::labs(x = "Change (percentage points)", y = "Rules", fill = NULL) +
      iq_chart_theme())
  }
  d[, `:=`(training_value = get(paste0("training_", kind)), holdout_value = get(paste0("holdout_", kind)))]
  d <- d[is.finite(training_value) & is.finite(holdout_value)]
  if (!nrow(d)) return(NULL)
  label <- tools::toTitleCase(kind)
  p <- ggplot2::ggplot(d, ggplot2::aes(training_value, holdout_value, colour = outcome, shape = outcome, text = rule)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#64748B") +
    ggplot2::geom_point(alpha = .67, size = 2) + ggplot2::scale_colour_manual(values = IQ_HOLDOUT_COLORS) +
    ggplot2::scale_shape_manual(values = c(Stable = 16, Unstable = 17, Unevaluable = 4)) +
    ggplot2::labs(x = paste("Training", tolower(label)), y = paste("Hold-out", tolower(label)), colour = NULL, shape = NULL) +
    iq_chart_theme()
  if (kind != "lift") p <- p + ggplot2::scale_x_continuous(labels = scales::label_percent(accuracy = .1)) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = .1))
  p
}

mod_holdout_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Hold-out Validation", "Discover rules in the earlier period and measure those same frozen rules in later invoices."),
    shiny::uiOutput(ns("timeline")), shiny::uiOutput(ns("metrics")),
    iq_card(shiny::tags$details(shiny::tags$summary("Discovery and stability settings"),
      iq_form(shiny::numericInput(ns("support"), "Training support (%)", 1, min = .001, max = 100, step = .1),
        shiny::numericInput(ns("confidence"), "Training confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("train_lift"), "Training lift must exceed", 1, min = 0, step = .1),
        shiny::numericInput(ns("max_length"), "Maximum itemset length", 3L, min = 2L, max = 10L),
        shiny::numericInput(ns("test_support"), "Hold-out support (%)", .5, min = 0, max = 100, step = .1),
        shiny::numericInput(ns("test_confidence"), "Hold-out confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("test_lift"), "Hold-out lift must exceed", 1, min = 0, step = .1),
        shiny::numericInput(ns("timeout"), "Per-method timeout (s)", 60, min = 1)),
      shiny::div(class = "button-row", shiny::actionButton(ns("run"), "Run temporal validation", class = "btn-primary"),
        shiny::actionButton(ns("cancel"), "Cancel job"))), class = "iq-holdout-settings"),
    shiny::div(class = "iq-card-grid", chart_card(ns, "lift", "Training vs hold-out lift"),
      chart_card(ns, "distribution", "Stability distribution"), chart_card(ns, "support_plot", "Training vs hold-out support"),
      chart_card(ns, "confidence_plot", "Training vs hold-out confidence")),
    chart_card(ns, "change", "Metric changes across periods"),
    iq_card("Frozen rules and outcomes", shiny::div(class = "form-row",
      shiny::selectInput(ns("status"), "Stability", c("All", "Stable", "Unstable", "Unevaluable")),
      shiny::downloadButton(ns("csv"), "Export validation CSV", class = "btn-outline-secondary")), DT::DTOutput(ns("table"))))
}

mod_holdout_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$run, tryCatch({
      path <- state$data_path()
      if (is.null(path)) stop("Prepare the Online Retail II workbook in Dataset Explorer first.")
      config <- benchmark_config(overrides = list(fractions = 1, supports = one_number(input$support, "Training support", .001, 100) / 100,
        repetitions = 1L, max_length = input$max_length, timeout_sec = input$timeout, mode = state$mode()))
      filters <- utils::modifyList(MBA_DEFAULT_RULES, list(confidence = one_number(input$confidence, "Training confidence", 0, 100) / 100,
        lift = one_number(input$train_lift, "Training lift floor", 0), max_length = config$max_length))
      criteria <- list(support = one_number(input$test_support, "Hold-out support", 0, 100) / 100,
        confidence = one_number(input$test_confidence, "Hold-out confidence", 0, 100) / 100,
        lift = one_number(input$test_lift, "Hold-out lift floor", 0))
      state$start("holdout", "run_holdout", list(data_path = path, config = config, rule_filters = filters, stability = criteria))
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 8)))
    shiny::observeEvent(input$cancel, state$cancel())
    output$timeline <- shiny::renderUI({
      h <- state$holdout()
      dates <- h$dates %||% state$data()$dates
      if (!NROW(dates)) return(iq_empty("Temporal windows unavailable", "Prepare a dataset to see both date periods."))
      shiny::div(class = "iq-timeline",
        lapply(seq_len(nrow(dates)), function(i) {
          row <- dates[i]
          train <- row$period == "training"
          count <- if (train) h$training_stats$transactions else h$holdout_stats$transactions
          shiny::div(shiny::strong(if (train) "Discovery period" else "Hold-out period"),
            shiny::span(paste(row$start_selected, "to", row$end_selected)),
            if (length(count)) shiny::p(class = "help-copy", paste(fmt_number(count), "baskets in the measured job")))
        }))
    })
    output$metrics <- shiny::renderUI({
      v <- state$holdout()
      if (is.null(v)) return(iq_empty("No temporal results", "Run validation to inspect whether frozen rules remain stable."))
      statuses <- iq_holdout_status(v$table$stability)
      iq_metric_grid(kpi("Frozen rules", fmt_number(v$total), "Discovery period", "rules"),
        kpi("Stable", fmt_number(v$stable), "Reached all hold-out criteria", "verify"),
        kpi("Unstable", fmt_number(sum(statuses == "Unstable")), "Below one or more thresholds", "activity"),
        kpi("Unevaluable", fmt_number(sum(statuses == "Unevaluable")), "At least one side absent", "layers"),
        kpi("Stability rate", fmt_pct(v$rate), paste("of", fmt_number(v$total), "frozen rules"), "holdout",
          paste("Support \u2265", fmt_pct(v$criteria$support, 2), "confidence \u2265", fmt_pct(v$criteria$confidence), "lift >", v$criteria$lift)))
    })
    selected <- function() {
      data <- state$holdout()$table
      if (NROW(data) && !identical(input$status %||% "All", "All"))
        data <- data[iq_holdout_status(stability) == input$status]
      data
    }
    public <- function() {
      d <- selected()
      if (!is.null(d)) d[, .(rule, training_support, holdout_support, delta_support, training_confidence,
        holdout_confidence, delta_confidence, training_lift, holdout_lift, delta_lift, training_count, holdout_count, stability)]
    }
    bind_table(output, "table", public, "No frozen rules match the current stability filter.", selection = "single", column_controls = TRUE)
    bind_csv(output, "csv", selected, "temporal-holdout-stability")
    shiny::observeEvent(input$table_rows_selected, {
      index <- input$table_rows_selected
      rows <- selected()
      if (length(index) != 1L || index > NROW(rows)) return()
      r <- rows[index]
      catalog <- state$data()$catalog
      iq_show_drawer("Temporal rule evidence",
        shiny::p(shiny::strong(paste(iq_product_names(r$lhs, catalog), "\u2192", iq_product_names(r$rhs, catalog)))),
        shiny::p(iq_status(r$stability)), shiny::h3("Discovery period"), iq_rule_metrics(r, "training_"),
        shiny::h3("Hold-out period"), iq_rule_metrics(r, "holdout_"))
    })
    charts <- c(lift = "lift", distribution = "distribution", support_plot = "support", confidence_plot = "confidence", change = "change")
    for (id in names(charts)) local({
      key <- id
      kind <- charts[[key]]
      bind_chart(output, key, function() iq_holdout_chart(state$holdout(), kind))
    })
  })
}

mod_methodology_ui <- function(id) {
  ns <- shiny::NS(id)
  sections <- c(objectives = "Objectives", kdd = "KDD workflow", algorithms = "Algorithms",
    metrics = "Metrics", setup = "Experimental setup", temporal = "Temporal validation", limits = "Limitations", sources = "References")
  panel <- function(key, ...) shiny::div(id = ns(key), class = "iq-method-section", iq_card(sections[[key]], ...))
  formula <- function(symbols) shiny::span(class = "iq-formula", symbols)
  shiny::tagList(section_intro("Methodology & About", MBA_TITLE),
    shiny::tags$nav(class = "iq-method-nav", `aria-label` = "Methodology sections",
      lapply(names(sections), function(key) shiny::a(href = paste0("#", ns(key)), sections[[key]]))),
    panel("objectives", shiny::p("Discover association rules from retail baskets, compare five exact mining methods under matched conditions, and measure whether rules recur in later invoices."),
      shiny::p("Online Retail II records invoices from a UK non-store retailer. Each valid invoice defines a basket, and each StockCode represents a product. The source workbook contains two worksheets."),
      shiny::p("A configuration passes verification when all five methods return the same itemsets and counts, including repeat-to-repeat agreement. Temporal stability uses the recorded support, confidence, and lift criteria.")),
    panel("kdd", iq_pipeline(),
      shiny::tags$details(shiny::tags$summary("Selection and preprocessing details"),
        shiny::p("Use midnight on December 1, 2010 to separate the worksheet date windows, then verify their invoice IDs are disjoint. Choose entire invoices using seeded nested samples."),
        shiny::p("Remove cancellations, invalid quantities and IDs, non-merchandise, blank descriptions, and duplicate invoice\u2013product pairs. Keep records with missing customer IDs.")),
      shiny::tags$details(shiny::tags$summary("Sparse transformation details"),
        shiny::p("Encode binary presence in sparse arules transactions. A shared rare-item filter uses a conservative count bound, and empty invoice rows remain in the denominator."))),
    panel("algorithms",
      shiny::p("The comparison measures computational efficiency. Exact algorithms should return identical frequent itemsets when the data and constraints match."),
      shiny::tags$table(class = "table", shiny::tags$thead(shiny::tags$tr(shiny::tags$th(scope = "col", "Algorithm"), shiny::tags$th(scope = "col", "Approach"))),
        shiny::tags$tbody(lapply(names(MBA_ALGORITHMS), function(key) shiny::tags$tr(shiny::tags$th(scope = "row", MBA_ALGORITHMS[[key]]),
          shiny::tags$td(IQ_METHODS[[key]])))))),
    panel("metrics", shiny::p("Let P(X) be the share of baskets containing every product in set X."),
      shiny::tags$dl(shiny::tags$dt("Support"), shiny::tags$dd(formula("P(A \u222a B)")),
        shiny::tags$dt("Confidence"), shiny::tags$dd(formula("P(A \u222a B) / P(A)")),
        shiny::tags$dt("Lift"), shiny::tags$dd(formula("Confidence / P(B)")),
        shiny::tags$dt("Leverage"), shiny::tags$dd(formula("P(A \u222a B) \u2212 P(A)P(B)")),
        shiny::tags$dt("Conviction"), shiny::tags$dd(formula("(1 \u2212 P(B)) / (1 \u2212 confidence)")),
        shiny::tags$dt("Joint transaction count"), shiny::tags$dd("Number of baskets containing every item on both sides.")),
      shiny::p("Conviction is undefined for 0/0 and may be infinite. Lift above one indicates co-purchase above the independence baseline.")),
    panel("setup", shiny::p("Each fim4r method receives the same absolute support count, item universe, and itemset length bounds. Each measured run uses a fresh, single-threaded worker."),
      shiny::p("Wall-clock time includes shared transaction conversion and the native call. Speedups pair successful runs by fraction, support, and repetition."),
      shiny::p("Mining peak memory uses an OS resident-memory high-water mark when attributable to the mining interval. Sampled RSS and lifetime peak are recorded separately.")),
    panel("temporal", shiny::p("Discover and freeze eligible rules only in the earlier window. Recompute their metrics on the complete valid later period with the item universe derived from training."),
      shiny::p("Stable rules meet the recorded hold-out support and confidence thresholds and exceed the lift floor. Rules with either side absent stay in the denominator and are marked unevaluable.")),
    panel("limits", shiny::p("The workbook represents one giftware retailer. Seasonality, wholesale purchases, assortment changes, and sparse evidence may affect stability."),
      shiny::p("Measured runtimes and memory are specific to the recorded hardware and experiment. Retail guidance describes observed associations. Use controlled retail tests to estimate causal effects.")),
    panel("sources", shiny::tags$ul(
      shiny::tags$li(shiny::a("Chen (2012). Online Retail II. UCI Machine Learning Repository. CC BY 4.0.", href = MBA_SOURCE)),
      shiny::tags$li(shiny::a("Agrawal and Srikant (1994). Fast Algorithms for Mining Association Rules. VLDB.", href = "https://www.vldb.org/conf/1994/P487.PDF")),
      shiny::tags$li(shiny::a("Han, Pei, and Yin (2000). Mining Frequent Patterns Without Candidate Generation. SIGMOD.", href = "https://doi.org/10.1145/342009.335372")),
      shiny::tags$li(shiny::a("Borgelt. Frequent Item Set Mining and Association Rule Induction for R.", href = "https://borgelt.net/fim4r.html")),
      shiny::tags$li(shiny::a("arules documentation", href = "https://michael.hahsler.net/arules/")))))
}
