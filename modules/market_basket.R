iq_date_baskets <- function(tx, lines, dates) {
  if (is.null(tx) || !length(dates) || anyNA(dates)) return(tx)
  ids <- arules::transactionInfo(tx)$transactionID
  bounds <- as.POSIXct(as.Date(dates), tz = "UTC") + c(0, 86400)
  selected <- unique(lines[invoice_date >= bounds[1L] & invoice_date < bounds[2L], invoice])
  tx[ids %in% selected]
}

mod_basket_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Market Basket Analysis", "Explore measured combinations and apply evidence filters to saved results."),
    shiny::div(class = "iq-basket-grid",
      shiny::tags$aside(class = "iq-stick", iq_card("Analysis filters",
        shiny::selectInput(ns("dataset"), "Dataset", "Online Retail II"),
        shiny::dateRangeInput(ns("dates"), "Invoice dates", start = "2009-12-01", end = "2011-12-09"),
        shiny::numericInput(ns("support"), "Minimum support (%)", 0, min = 0, max = 100, step = .1),
        shiny::numericInput(ns("confidence"), "Minimum confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("lift"), "Lift must exceed", 1, min = 0, step = .1),
        shiny::numericInput(ns("count"), "Minimum supporting baskets", 1, min = 1),
        shiny::sliderInput(ns("length"), "Products per itemset", min = 2, max = 10, value = c(2, 4)),
        shiny::selectizeInput(ns("products"), "Include products", choices = NULL, multiple = TRUE),
        shiny::div(class = "button-row", shiny::actionButton(ns("apply"), "Apply", class = "btn-primary"),
          shiny::actionButton(ns("reset"), "Reset")))),
      shiny::div(shiny::uiOutput(ns("scope")),
        iq_tabs(
          bslib::nav_panel("Frequent itemsets", shiny::downloadButton(ns("export"), "Export itemsets", class = "btn-outline-secondary"), DT::DTOutput(ns("itemsets"))),
          bslib::nav_panel("Rule summary", DT::DTOutput(ns("rules")))),
        chart_card(ns, "combos", "Most frequent product combinations", "270px"),
        chart_card(ns, "cooccur", "Product co-occurrence", "328px"),
        chart_card(ns, "distribution", "Basket size distribution", "255px")),
      shiny::tags$aside(class = "iq-stick", iq_card("Current evidence", shiny::uiOutput(ns("evidence"))))))
}

mod_basket_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    filters <- shiny::reactiveVal(NULL)
    bounds <- shiny::reactive({
      d <- state$data()
      if (!is.null(d)) as.Date(range(d$lines$invoice_date), tz = "UTC")
    })
    shiny::observeEvent(state$data(), {
      d <- state$data()
      defaults <- bounds()
      shiny::updateDateRangeInput(session, "dates", start = defaults[1L], end = defaults[2L], min = defaults[1L], max = defaults[2L])
      shiny::updateSelectizeInput(session, "products", choices = product_choices(d$catalog), server = TRUE)
      filters(NULL)
    })
    shiny::observeEvent(input$reset, {
      date <- bounds()
      if (length(date)) shiny::updateDateRangeInput(session, "dates", start = date[1L], end = date[2L])
      shiny::updateNumericInput(session, "support", value = 0)
      shiny::updateNumericInput(session, "confidence", value = 30)
      shiny::updateNumericInput(session, "lift", value = 1)
      shiny::updateNumericInput(session, "count", value = 1)
      shiny::updateSliderInput(session, "length", value = c(2, 4))
      shiny::updateSelectizeInput(session, "products", selected = character())
      filters(NULL)
    })
    shiny::observeEvent(input$apply, tryCatch({
      date <- input$dates
      if (length(date) != 2L || anyNA(date) || date[1L] > date[2L]) stop("Choose an ordered invoice date range.")
      filters(list(dates = date, support = one_number(input$support, "Support", 0, 100) / 100,
        confidence = one_number(input$confidence, "Confidence", 0, 100) / 100, lift = one_number(input$lift, "Lift", 0),
        count = one_number(input$count, "Supporting baskets", 1, integer = TRUE),
        min_length = input$length[[1]], max_length = input$length[[2]], products = input$products))
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    selected <- shiny::reactive({
      f <- filters()
      tx <- state$transactions()
      if (is.null(tx) || is.null(f$dates) || isTRUE(all(f$dates == bounds()))) return(list(tx = tx, sliced = FALSE))
      list(tx = iq_date_baskets(tx, state$data()$lines, f$dates), sliced = TRUE)
    })
    counts <- shiny::reactive({
      a <- state$analysis()
      tx <- selected()$tx
      if (is.null(a) || !length(tx)) return(NULL)
      rows <- a$itemsets
      if (selected()$sliced) {
        rows <- data.table::copy(rows)
        rows[, count := as.integer(absolute_support(itemset, tx))]
        rows[, support := count / length(tx)]
        rows <- rows[count > 0]
      }
      rows
    })
    itemsets <- shiny::reactive({
      rows <- counts()
      f <- filters()
      if (is.null(rows)) return(NULL)
      rows <- rows[size >= (f$min_length %||% 2) & size <= (f$max_length %||% 4) &
        support >= (f$support %||% 0) & count >= (f$count %||% 1)]
      if (length(f$products)) rows <- rows[vapply(split_keys(itemset), function(x) all(f$products %in% x), logical(1))]
      rows[order(-count, itemset)]
    })
    rules <- shiny::reactive({
      a <- state$analysis()
      rows <- itemsets()
      if (is.null(rows)) return(NULL)
      f <- filters()
      criteria <- list(confidence = f$confidence %||% .3, lift = f$lift %||% 1,
        min_length = f$min_length %||% 2, max_length = f$max_length %||% 4)
      r <- if (selected()$sliced) generate_rules(rows, selected()$tx, confidence = criteria$confidence, max_length = criteria$max_length)
        else a$rules[itemset %in% rows$itemset]
      with_stability(filter_rules(r, criteria), state$holdout())
    })
    output$scope <- shiny::renderUI({
      a <- state$analysis()
      if (is.null(a)) return(iq_empty("Choose a verified experiment", "The basket explorer uses saved five-way results.", "mining", "Open Mining Lab"))
      if (is.null(selected()$tx)) return(iq_empty("Transaction cache unavailable", "Reopen this project at its saved location or rerun the same configuration."))
      shiny::p(class = "help-copy", if (selected()$sliced)
        paste(fmt_number(length(selected()$tx)), "archived baskets in this date window. Counts are recalculated for saved candidates. A new experiment is needed to discover other itemsets.")
        else paste(fmt_number(length(selected()$tx)), "baskets in the active verified configuration."))
    })
    public <- function() {
      rows <- itemsets()
      if (!is.null(rows)) {
        rows[, .(products = iq_product_names(itemset, state$data()$catalog), itemset, size, count, support)]
      }
    }
    bind_table(output, "itemsets", public, column_controls = TRUE)
    bind_csv(output, "export", public, "basket-itemsets")
    bind_table(output, "rules", function() {
      r <- rules()
      if (!is.null(r)) r[, .(lhs, rhs, support, confidence, lift, count, stability)]
    })
    bind_chart(output, "combos", function() {
      r <- head(public(), 8)
      if (!NROW(r)) return(NULL)
      ggplot2::ggplot(r, ggplot2::aes(count, stats::reorder(itemset, count), text = products)) +
        ggplot2::geom_col(fill = "#2563eb", width = .65) + ggplot2::labs(y = "StockCodes", x = "Joint baskets") + iq_chart_theme()
    })
    bind_chart(output, "cooccur", function() {
      tx <- selected()$tx
      if (length(tx)) cooccurrence_plot(tx, 14)
    })
    bind_chart(output, "distribution", function() {
      tx <- selected()$tx
      if (length(tx)) iq_basket_distribution(arules::size(tx))
    })
    output$evidence <- shiny::renderUI({
      r <- rules()
      sets <- public()
      tx <- selected()$tx
      if (!length(tx)) return(iq_empty("No baskets in this view", "Change the date range or select a measured configuration."))
      sizes <- table(arules::size(tx))
      iq_facts(c("Most frequent combination", "Highest lift", "Most common basket size", "Qualifying rules", "Rules matched as stable"),
        list(if (NROW(sets)) paste(sets$itemset[1], "\u00b7", fmt_number(sets$count[1]), "baskets") else "\u2014",
          if (NROW(r)) paste0(fmt_number(r$lift[1], 2), "\u00d7") else "\u2014",
          paste(names(sizes)[which.max(sizes)], "products"), fmt_number(NROW(r)),
          if (is.null(state$holdout())) "No hold-out result" else fmt_number(sum(r$stability == "Stable"))))
    })
  })
}
