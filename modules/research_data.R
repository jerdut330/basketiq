iq_activity_plot <- function(lines) {
  daily <- lines[, .(date = as.Date(min(invoice_date), tz = "UTC")), by = .(invoice, period)]
  weekly <- daily[, .(transactions = .N), by = .(week = as.Date(cut(date, "week")), period)][order(week)]
  weekly[, window := ifelse(period == "training", "Discovery", "Hold-out")]
  ggplot2::ggplot(weekly, ggplot2::aes(week, transactions, colour = window, group = window,
    text = paste(format(week, "%d %b %Y"), scales::comma(transactions), sep = " \u00b7 "))) +
    ggplot2::geom_line(linewidth = .65) + ggplot2::geom_point(size = 1.15) +
    ggplot2::scale_colour_manual(values = c(Discovery = "#2563eb", `Hold-out` = "#0d9488")) +
    ggplot2::scale_y_continuous(labels = scales::label_comma()) +
    ggplot2::labs(x = NULL, y = "Invoices per week", colour = NULL) + iq_chart_theme()
}

iq_basket_distribution <- function(sizes) {
  distribution_plot(sizes, "Distinct products per basket", "Baskets", binwidth = 5) + iq_chart_theme()
}

iq_popularity_plot <- function(data) {
  x <- head(data, 10L)
  label <- paste0(substr(x$description, 1, 21), ifelse(nchar(x$description) > 21, "\u2026", ""))
  ggplot2::ggplot(x, ggplot2::aes(count, stats::reorder(paste0(label, " [", stock_code, "]"), count),
    text = paste(description, stock_code, scales::comma(count), sep = " \u00b7 "))) +
    ggplot2::geom_col(fill = "#2563eb", width = .61) +
    ggplot2::scale_x_continuous(labels = scales::label_comma()) +
    ggplot2::labs(x = "Baskets", y = NULL) + iq_chart_theme()
}

mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "iq-hero", shiny::div(
      shiny::div(class = "iq-hero-tag", iq_icon("basket", 16), IQ_TAGLINE),
      section_intro("Retail Intelligence Overview", "Explore purchasing patterns, product relationships, and association mining performance.")),
      shiny::div(class = "iq-hero-actions", iq_nav_button("mining", "Open Mining Lab"),
        iq_nav_button("basket", "Explore baskets", "btn btn-primary"))),
    shiny::uiOutput(ns("metrics")),
    iq_section("Purchasing activity", "Invoice-level activity and product frequency from the prepared dataset."),
    shiny::div(class = "iq-dashboard-grid", chart_card(ns, "activity", "Transaction activity", "309px"),
      chart_card(ns, "popular", "Most purchased products", "309px")),
    shiny::div(class = "iq-card-grid", chart_card(ns, "basket_sizes", "Basket size distribution", "250px"),
      chart_card(ns, "quality", "Rule quality \u00b7 support and confidence", "250px")),
    shiny::div(class = "iq-dashboard-grid",
      iq_card("Strongest measured associations", shiny::uiOutput(ns("top_rules")), iq_nav_button("rules", "View association rules")),
      shiny::div(iq_card("Research snapshot", shiny::uiOutput(ns("research"))),
        iq_card("Recent activity", shiny::uiOutput(ns("events"))))))
}

mod_dashboard_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    rules <- shiny::reactive({
      a <- state$analysis()
      if (!is.null(a)) filter_rules(a$rules, list(confidence = state$rule_confidence()))
    })
    output$metrics <- shiny::renderUI({
      d <- state$data()
      a <- state$analysis()
      h <- state$holdout()
      iq_metric_grid(
        kpi("Transactions", fmt_number(d$transaction_count), "Valid cleaned invoices", "basket"),
        kpi("Unique products", fmt_number(d$product_count), "Distinct StockCodes", "bundles"),
        kpi("Frequent itemsets", fmt_number(if (!is.null(a)) nrow(a$itemsets)), "Verified configuration", "layers"),
        kpi("Association rules", fmt_number(if (!is.null(rules())) nrow(rules())), "Current rule thresholds", "rules"),
        kpi("Stable rules", fmt_number(h$stable), if (is.null(h)) "Run temporal validation" else paste(fmt_pct(h$rate), "of frozen rules"), "verify"),
        kpi("Average basket size", fmt_number(if (!is.null(d)) mean(d$basket_sizes), 1), "Distinct products per invoice", "activity"))
    })
    activity <- shiny::reactive({ d <- state$data(); if (!is.null(d)) iq_activity_plot(d$lines) })
    bind_chart(output, "activity", activity, "Prepare the dataset in Dataset Explorer to view invoice activity.")
    bind_chart(output, "popular", function() {d <- state$data(); if (!is.null(d)) iq_popularity_plot(d$frequency)})
    bind_chart(output, "basket_sizes", function() {d <- state$data(); if (!is.null(d)) iq_basket_distribution(d$basket_sizes)})
    bind_chart(output, "quality", function() rule_plot(rules(), "scatter"))
    output$top_rules <- shiny::renderUI({
      rows <- head(rules(), 5)
      if (!NROW(rows)) return(iq_empty("No qualifying associations", "Choose a verified configuration or run a five-way comparison.", "mining", "Open Mining Lab"))
      catalog <- state$data()$catalog
      shiny::div(class = "iq-list", lapply(seq_len(nrow(rows)), function(i) {
        row <- rows[i]
        shiny::div(class = "iq-list-row", shiny::span(shiny::strong(iq_product_names(row$lhs, catalog)),
          shiny::tags$small(paste("\u2192", iq_product_names(row$rhs, catalog)))),
          shiny::span(iq_badge(paste0(fmt_number(row$lift, 2), "\u00d7 lift"), "good"), shiny::tags$small(paste(fmt_number(row$count), "baskets"))))
      }))
    })
    output$research <- shiny::renderUI({
      b <- state$benchmark()
      h <- state$holdout()
      winners <- algorithm_findings(b)$winners
      active <- state$analysis()
      winner <- if (!is.null(active) && NROW(winners)) {
        keys <- mapply(config_key, winners$fraction, winners$support, USE.NAMES = FALSE)
        winners$fastest[match(state$config_key(), keys)]
      }
      iq_facts(c("Available miners", "Completed experiments", "Fastest in active configuration", "Verified configurations", "Temporal validation"),
        list(paste(length(MBA_ALGORITHMS), "exact algorithms"),
          fmt_number(nrow(state$history())), if (length(winner) && !is.na(winner)) winner else "Select a verified configuration",
          if (is.null(b)) "Pending" else paste(sum(b$verification$configurations$fully_validated), "of", nrow(b$verification$configurations)),
          if (is.null(h)) "Pending" else paste(fmt_pct(h$rate), "stable")))
    })
    output$events <- shiny::renderUI({
      d <- state$data()
      history <- state$history()
      if (is.null(d)) return(iq_empty("No dataset prepared", "Import Online Retail II to begin.", "dataset", "Open Dataset Explorer"))
      analyzed <- !is.null(state$analysis())
      events <- c("Dataset prepared", if (analyzed) "Association rules available", head(history$type, 3))
      dates <- c(format(file.mtime(state$data_path()), "%d %b %Y"),
        if (analyzed) format(file.mtime(state$benchmark()$path), "%d %b %Y"), head(history$created, 3))
      shiny::div(class = "iq-list", Map(function(event, date) shiny::div(class = "iq-list-row",
        shiny::span(shiny::strong(event)), shiny::span(shiny::tags$small(date))), events, dates))
    })
  })
}

mod_dataset_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Dataset Explorer", "Inspect Online Retail II, trace cleaning decisions, and explore its purchasing patterns."),
    iq_card("Dataset source", shiny::div(class = "form-row",
      shiny::fileInput(ns("workbook"), "Upload compatible workbook", accept = ".xlsx"),
      shiny::actionButton(ns("prepare"), "Prepare dataset", class = "btn-primary")),
      shiny::p(class = "help-copy", "Uses the local Online Retail II workbook when no file is selected. The official UCI source is the download fallback.")),
    iq_tabs(id = ns("tab"),
      bslib::nav_panel("Overview", value = "overview", shiny::uiOutput(ns("summary")), iq_pipeline(),
        table_card(ns, "dates", "Worksheet date windows")),
      bslib::nav_panel("Raw Data", value = "raw", shiny::div(class = "iq-data-preview",
        shiny::div(class = "button-row", shiny::actionButton(ns("load_raw"), "Load complete raw records"),
          shiny::downloadButton(ns("raw_csv"), "Export raw records", class = "btn-outline-secondary")),
        shiny::uiOutput(ns("raw_scope")), DT::DTOutput(ns("raw")))),
      bslib::nav_panel("Cleaned Data", value = "clean",
        shiny::downloadButton(ns("clean_csv"), "Export cleaned records", class = "btn-outline-secondary"), DT::DTOutput(ns("clean"))),
      bslib::nav_panel("Data Quality", value = "quality", shiny::uiOutput(ns("quality_metrics")),
        iq_pipeline(), chart_card(ns, "clean_plot", "Invoice lines removed at each cleaning stage"),
        shiny::div(class = "iq-card-grid", table_card(ns, "cleaning", "Cleaning reconciliation"), table_card(ns, "missing", "Missing values")),
        table_card(ns, "excluded", "Excluded StockCodes")),
      bslib::nav_panel("Product Distribution", value = "products", shiny::div(class = "iq-card-grid",
        chart_card(ns, "freq", "Most purchased products"), chart_card(ns, "freq_dist", "Product frequency distribution")),
        table_card(ns, "products", "Product catalogue")),
      bslib::nav_panel("Transaction Analysis", value = "transactions", shiny::div(class = "iq-card-grid",
        chart_card(ns, "activity", "Weekly transaction activity"), chart_card(ns, "basket", "Basket sizes before and after cleaning")),
        table_card(ns, "countries", "Countries in the source workbook"))))
}

mod_dataset_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    raw_records <- shiny::reactiveVal(NULL)
    uploaded_path <- shiny::reactiveVal(NULL)
    shiny::observeEvent(state$data_path(), raw_records(NULL), ignoreInit = TRUE)
    shiny::observeEvent(input$prepare, {
      upload <- input$workbook
      if (!is.null(upload)) uploaded_path(upload$datapath)
      state$start("dataset", "prepare_from_app", list(if (is.null(upload)) NULL else upload$datapath))
    })
    shiny::observeEvent(input$load_raw, {
      d <- state$data()
      if (!is.null(raw_records())) return()
      candidates <- c(uploaded_path(), default_workbook())
      matching <- candidates[file.exists(candidates)]
      matching <- matching[vapply(matching, function(path) identical(d$checksum,
        digest::digest(file = path, algo = "sha256")), logical(1))]
      path <- head(matching, 1L)
      if (is.null(d) || !length(path)) {
        shiny::showNotification("The matching workbook is unavailable locally. The prepared raw preview is still available.", type = "warning")
        return()
      }
      shiny::withProgress(message = "Reading both worksheets", {
        tryCatch(raw_records(load_retail(path)),
          error = function(e) shiny::showNotification(paste("Could not read raw records.", conditionMessage(e)), type = "error"))
      })
    })
    raw <- function() raw_records() %||% state$data()$raw_preview
    clean <- function() state$data()$lines
    output$raw_scope <- shiny::renderUI({
      d <- state$data()
      if (is.null(d)) return(iq_empty("Dataset unavailable", "Prepare or upload a workbook to inspect its rows."))
      shiny::p(class = "help-copy", if (is.null(raw_records())) paste("Preview of the first", nrow(d$raw_preview), "rows. Load the complete workbook for full search and export.")
        else paste(fmt_number(nrow(raw_records())), "rows available through server-side search and pagination."))
    })
    output$summary <- shiny::renderUI({
      d <- state$data()
      if (is.null(d)) return(iq_empty("No dataset prepared", "Use Prepare dataset to start the dataset pipeline."))
      o <- d$overview
      shiny::tagList(iq_metric_grid(kpi("Original rows", fmt_number(o$lines), "Both worksheets", "dataset"),
        kpi("Cleaned rows", fmt_number(nrow(d$lines)), "Retained invoice\u2013product pairs", "verify"),
        kpi("Valid invoices", fmt_number(d$transaction_count), "Distinct cleaned baskets", "basket"),
        kpi("Unique products", fmt_number(d$product_count), "Distinct StockCodes", "bundles"),
        kpi("Countries", fmt_number(o$countries), "Source workbook", "dataset")),
        iq_facts(c("Dataset", "Source and license", "Source date range", "SHA-256"),
          list("Online Retail II", shiny::a("UCI Machine Learning Repository \u00b7 CC BY 4.0", href = MBA_SOURCE, target = "_blank", rel = "noopener"),
            paste(substr(o$start, 1, 10), "to", substr(o$end, 1, 10)), shiny::code(d$checksum))))
    })
    output$quality_metrics <- shiny::renderUI({
      d <- state$data()
      if (!is.null(d)) iq_metric_grid(kpi("Before cleaning", fmt_number(d$overview$lines), "Raw workbook rows", "dataset"),
        kpi("Removed records", fmt_number(sum(d$report$removed)), "Across all cleaning stages", "activity"),
        kpi("After cleaning", fmt_number(nrow(d$lines)), fmt_pct(nrow(d$lines) / d$overview$lines), "verify"),
        kpi("Retained without customer ID", fmt_number(d$raw_missing_customer_kept), "Invoice remains the basket key", "basket"))
    })
    fields <- c(dates = "dates", cleaning = "report", excluded = "excluded_codes", missing = "missing", countries = "countries", products = "frequency")
    for (id in names(fields)) local({
      key <- id
      column <- fields[[key]]
      bind_table(output, key, function() state$data()[[column]], "Prepare the dataset to see these records.", column_controls = TRUE)
    })
    for (id in c("raw", "clean")) local({
      key <- id
      values <- if (key == "raw") raw else clean
      bind_table(output, key, values, "Prepare the dataset to see these records.", selection = "single",
        column_controls = TRUE, row_filter = "top")
      bind_csv(output, paste0(key, "_csv"), values, paste0(key, "-invoice-lines"))
      shiny::observeEvent(input[[paste0(key, "_rows_selected")]], {
        row <- input[[paste0(key, "_rows_selected")]]
        rows <- values()
        if (length(row) == 1L && row <= NROW(rows)) {
          record <- as.list(rows[row])
          iq_show_drawer(paste("Invoice", record$invoice), iq_facts(iq_column_names(names(record)), lapply(record, as.character)))
        }
      })
    })
    bind_chart(output, "clean_plot", function() {
      d <- state$data()
      if (is.null(d)) return(NULL)
      ggplot2::ggplot(d$report[-1L], ggplot2::aes(removed, stats::reorder(step, removed))) +
        ggplot2::geom_col(fill = "#2563eb", width = .65) + ggplot2::scale_x_continuous(labels = scales::label_comma()) +
        ggplot2::labs(x = "Rows removed", y = NULL) + iq_chart_theme()
    })
    bind_chart(output, "basket", function() {
      d <- state$data()
      if (is.null(d)) return(NULL)
      x <- data.table::data.table(size = c(d$raw_baskets, d$basket_sizes),
        stage = rep(c("Before cleaning", "After cleaning"), c(length(d$raw_baskets), length(d$basket_sizes))))
      ggplot2::ggplot(x, ggplot2::aes(size, colour = stage)) + ggplot2::geom_freqpoly(binwidth = 5, linewidth = .8) +
        ggplot2::scale_colour_manual(values = c("Before cleaning" = "#64748b", "After cleaning" = "#2563eb")) +
        ggplot2::labs(x = "Distinct StockCodes per invoice", y = "Invoices", colour = NULL) + iq_chart_theme()
    })
    bind_chart(output, "activity", function() { d <- state$data(); if (!is.null(d)) iq_activity_plot(d$lines) })
    bind_chart(output, "freq", function() { d <- state$data(); if (!is.null(d)) iq_popularity_plot(d$frequency) })
    bind_chart(output, "freq_dist", function() { d <- state$data(); if (!is.null(d))
      distribution_plot(log10(d$frequency$count), "Log\u2081\u2080 baskets containing product", "Distinct products") + iq_chart_theme() })
  })
}
