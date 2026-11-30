iq_rule_metrics <- function(row, prefix = "") {
  cols <- paste0(prefix, c("support", "confidence", "lift", "leverage", "conviction", "count"))
  values <- lapply(cols, function(col) row[[col]][1L])
  values <- list(fmt_pct(values[[1L]], 2), fmt_pct(values[[2L]], 2), paste0(fmt_number(values[[3L]], 2), "\u00d7"),
    fmt_number(values[[4L]], 5), fmt_number(values[[5L]], 3), fmt_number(values[[6L]]))
  shiny::div(class = "iq-rule-metrics", Map(function(label, v) shiny::div(shiny::tags$small(label), shiny::strong(v)),
    c("Support", "Confidence", "Lift", "Leverage", "Conviction", "Transactions"), values))
}

iq_rule_detail <- function(row, catalog, validation = NULL) {
  lhs <- iq_product_names(row$lhs, catalog)
  rhs <- iq_product_names(row$rhs, catalog)
  matched <- if (!is.null(validation)) validation$table[rule == row$rule[[1L]]]
  shiny::tagList(
    shiny::p(shiny::strong("Antecedent"), shiny::br(), lhs, shiny::br(), shiny::code(row$lhs)),
    shiny::p(shiny::strong("Consequent"), shiny::br(), rhs, shiny::br(), shiny::code(row$rhs)),
    shiny::p(sprintf("Among %s baskets containing %s, %s also contained %s (%s).",
      fmt_number(row$lhs_count), lhs, fmt_number(row$count), rhs, fmt_pct(row$confidence))),
    iq_rule_metrics(row), shiny::p(iq_status(row$stability %||% "No hold-out result")),
    if (NROW(matched)) shiny::tagList(shiny::h3("Discovery period"), iq_rule_metrics(matched, "training_"),
      shiny::h3("Hold-out period"), iq_rule_metrics(matched, "holdout_")),
    shiny::p(class = "help-copy", "Related products are the StockCodes on both sides. Lift describes observed co-purchase relative to independence." ))
}

iq_graph_data <- function(rules, catalog, frequency, metric = "lift", dark = FALSE) {
  if (is.null(rules) || !nrow(rules)) return(NULL)
  products <- sort(unique(unlist(split_keys(c(rules$lhs, rules$rhs)))), method = "radix")
  labels <- iq_product_names(products, catalog)
  frequency <- stats::setNames(frequency$count, frequency$stock_code)
  counts <- as.numeric(frequency[products])
  counts[is.na(counts)] <- 0
  nodes <- data.table::data.table(id = products, label = paste0(substr(labels, 1, 20), " [", products, "]"),
    title = paste0(htmltools::htmlEscape(labels), " \u00b7 ", products, "<br>", scales::comma(counts), " baskets"),
    group = "product", size = 10 + 14 * sqrt(counts / max(1, counts)), shape = "dot")
  scores <- rules[[metric]]
  ratio <- if (diff(range(scores)) > 0) (scores - min(scores)) / diff(range(scores)) else rep(.5, length(scores))
  edges <- lapply(seq_len(nrow(rules)), function(i) {
    r <- rules[i]
    lhs <- split_keys(r$lhs)[[1]]
    rhs <- split_keys(r$rhs)[[1]]
    multi <- length(lhs) + length(rhs) > 2
    id <- paste0("rule:", i)
    tip <- paste0(htmltools::htmlEscape(paste(iq_product_names(r$lhs, catalog), "\u2192", iq_product_names(r$rhs, catalog))),
      "<br>Support ", fmt_pct(r$support, 2), " \u00b7 Confidence ", fmt_pct(r$confidence, 2),
      " \u00b7 Lift ", fmt_number(r$lift, 2), "\u00d7 \u00b7 ", fmt_number(r$count), " baskets")
    if (multi) nodes <<- data.table::rbindlist(list(nodes,
      data.table::data.table(id = id, label = paste("Rule", i), title = tip, group = "rule", size = 10, shape = "diamond")))
    data.table::data.table(from = if (multi) c(lhs, rep(id, length(rhs))) else lhs,
      to = if (multi) c(rep(id, length(lhs)), rhs) else rhs, title = tip, width = 1.25 + 4 * ratio[[i]], arrows = "to")
  })
  list(nodes = nodes, edges = data.table::rbindlist(edges), text = if (dark) "#f1f5f9" else "#0f172a")
}

mod_rules_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Association Rules", "Examine directional relationships, their supporting baskets, and how they hold up over time."),
    iq_tabs(
      bslib::nav_panel("Rules", iq_form(shiny::selectizeInput(ns("lhs"), "Antecedent contains", choices = NULL, multiple = TRUE),
        shiny::selectizeInput(ns("rhs"), "Consequent contains", choices = NULL, multiple = TRUE),
        shiny::numericInput(ns("support"), "Minimum support (%)", 0, min = 0, max = 100, step = .05),
        shiny::numericInput(ns("confidence"), "Minimum confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("lift"), "Lift must exceed", 1, min = 0, step = .05),
        shiny::numericInput(ns("count"), "Supporting baskets", 1, min = 1),
        shiny::sliderInput(ns("length"), "Products per rule", min = 2, max = 10, value = c(2, 4)),
        shiny::selectInput(ns("sort"), "Rank by", choices = c(Lift = "lift", Support = "support", Confidence = "confidence",
          Transactions = "count", Leverage = "leverage", Conviction = "conviction"))),
        shiny::div(class = "button-row", shiny::checkboxInput(ns("single"), "Single-product consequent", TRUE),
          shiny::checkboxInput(ns("redundant"), "Remove confidence-redundant rules", FALSE),
          shiny::downloadButton(ns("export"), "Export filtered rules", class = "btn-outline-secondary")),
        shiny::p(class = "help-copy", "Select a row to inspect both sides and the matching temporal evidence. Hold Shift to sort multiple columns."),
        DT::DTOutput(ns("rules"))),
      bslib::nav_panel("Product network", bslib::card(full_screen = TRUE,
        bslib::card_header("Interactive product relationship network"),
        bslib::card_body(iq_form(
          shiny::numericInput(ns("net_support"), "Minimum support (%)", 0, min = 0, max = 100, step = .1),
          shiny::numericInput(ns("net_confidence"), "Minimum confidence (%)", 30, min = 0, max = 100),
          shiny::numericInput(ns("net_lift"), "Lift must exceed", 1, min = 0, step = .1),
          shiny::numericInput(ns("net_limit"), "Maximum rules", 14, min = 1, max = 40),
          shiny::selectInput(ns("net_metric"), "Edge width", c(Lift = "lift", Confidence = "confidence", Support = "support"))),
          shiny::div(class = "button-row", shiny::actionButton(ns("net_reset"), "Reset layout"),
            shiny::downloadButton(ns("network_png"), "Export static PNG", class = "btn-outline-secondary")),
          shiny::p(class = "help-copy", "Circles are products sized by their frequency in the measured baskets. Diamonds preserve multi-product rules. Arrows point toward the consequent. Select a node to highlight its neighbors."),
          visNetwork::visNetworkOutput(ns("network"), height = "490px")))),
      bslib::nav_panel("Metric distributions", shiny::div(class = "iq-card-grid",
        chart_card(ns, "scatter", "Rule support and confidence"), chart_card(ns, "lift_chart", "Strongest rules by lift")),
        chart_card(ns, "heat", "Product co-occurrence", "380px"))))
}

mod_rules_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      d <- state$data()
      choices <- if (is.null(d)) character() else product_choices(d$catalog)
      shiny::updateSelectizeInput(session, "lhs", choices = choices, server = TRUE)
      shiny::updateSelectizeInput(session, "rhs", choices = choices, server = TRUE)
    })
    shiny::observeEvent(state$rule_confidence(), shiny::updateNumericInput(session, "confidence", value = 100 * state$rule_confidence()))
    rules <- shiny::reactive({
      a <- state$analysis()
      if (is.null(a)) return(NULL)
      limits <- input$length %||% c(2,4)
      filters <- list(support = (input$support %||% 0) / 100, confidence = (input$confidence %||% 30) / 100,
        lift = input$lift %||% 1, count = input$count %||% 1, min_length = limits[[1]], max_length = limits[[2]],
        single_rhs = input$single %||% TRUE, redundant = input$redundant %||% FALSE)
      with_stability(filter_rules(a$rules, filters, input$lhs, input$rhs, input$sort %||% "lift"), state$holdout())
    })
    public <- function() {
      r <- rules()
      if (!is.null(r)) r[, .(lhs, rhs, support, confidence, lift, leverage, conviction, count, stability)]
    }
    bind_table(output, "rules", public, "Choose a verified configuration and adjust the rule filters.", selection = "single",
      column_controls = TRUE, widths = TRUE)
    bind_csv(output, "export", public, "association-rules")
    shiny::observeEvent(input$rules_rows_selected, {
      row <- input$rules_rows_selected
      r <- rules()
      if (length(row) == 1L && row <= NROW(r))
        iq_show_drawer("Association rule detail", iq_rule_detail(r[row], state$data()$catalog, state$holdout()))
    })
    bind_chart(output, "scatter", function() rule_plot(rules(), "scatter"))
    bind_chart(output, "lift_chart", function() rule_plot(rules(), "lift", 15))
    bind_chart(output, "heat", function() { tx <- state$transactions(); if (!is.null(tx)) cooccurrence_plot(tx, 14) })
    network_rules <- shiny::reactive({
      a <- state$analysis()
      if (is.null(a)) return(NULL)
      filters <- list(support = (input$net_support %||% 0) / 100, confidence = (input$net_confidence %||% 30) / 100,
        lift = input$net_lift %||% 1, single_rhs = FALSE, max_length = 10)
      head(filter_rules(a$rules, filters), one_number(input$net_limit %||% 14, "Network rule limit", 1, 40, TRUE))
    })
    output$network <- visNetwork::renderVisNetwork({
      input$net_reset
      r <- network_rules()
      shiny::validate(shiny::need(NROW(r) > 0, "Select a verified configuration with rules matching the network filters."))
      tx <- state$transactions()
      counts <- arules::itemFrequency(tx, type = "absolute")
      freq <- data.table::data.table(stock_code = names(counts), count = unname(counts))
      graph <- iq_graph_data(r, state$data()$catalog, freq, input$net_metric %||% "lift", state$theme() == "dark")
      widget <- visNetwork::visNetwork(graph$nodes, graph$edges, width = "100%", height = "490px")
      widget <- visNetwork::visGroups(widget, groupname = "product", color = "#2563eb", font = list(color = graph$text, size = 12))
      widget <- visNetwork::visGroups(widget, groupname = "rule", color = "#0d9488", font = list(color = graph$text, size = 12))
      widget <- visNetwork::visEdges(widget, color = list(color = "#7b94b7", highlight = "#2563eb"), smooth = list(type = "dynamic"))
      widget <- visNetwork::visOptions(widget, highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE), nodesIdSelection = TRUE)
      widget <- visNetwork::visInteraction(widget, hover = TRUE, dragNodes = TRUE, zoomView = TRUE, dragView = TRUE,
        navigationButtons = TRUE, keyboard = list(enabled = TRUE, bindToWindow = FALSE))
      visNetwork::visLayout(widget, randomSeed = 502)
    })
    output$network_png <- shiny::downloadHandler(filename = function() "association-rule-network.png", content = function(file) {
      r <- require_value(network_rules(), "No network rules are available.")
      grDevices::png(file, width = 1500, height = 1050, res = 150, bg = "white")
      on.exit(grDevices::dev.off())
      requireNamespace("arulesViz", quietly = TRUE)
      graphics::plot(as_arules(r), method = "graph", engine = "igraph")
    })
  })
}

mod_recommendations_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Product Recommendations", "Build a basket and find complementary items supported by observed purchasing patterns."),
    shiny::div(class = "iq-split", shiny::div(class = "iq-stick",
      iq_card("Your basket", shiny::radioButtons(ns("mode"), "Selection mode", c("Single product" = "single", "Multi-product basket" = "basket")),
        shiny::selectizeInput(ns("products"), "Find products by name or StockCode", choices = NULL, multiple = TRUE),
        shiny::uiOutput(ns("basket")),
        shiny::actionButton(ns("clear"), "Clear basket")),
      iq_card("Evidence filters", iq_form(shiny::numericInput(ns("confidence"), "Minimum confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("lift"), "Lift must exceed", 1, min = 0),
        shiny::numericInput(ns("support"), "Minimum support (%)", 0, min = 0, max = 100),
        shiny::numericInput(ns("count"), "Supporting baskets", 1, min = 1)))),
      shiny::div(iq_section("Recommended products", action = shiny::downloadButton(ns("export"), "Export CSV", class = "btn-outline-secondary")),
        shiny::uiOutput(ns("cards")), table_card(ns, "recommendations", "Recommendation evidence"),
        table_card(ns, "bundles", "Candidate bundles"))))
}

mod_recommendations_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      d <- state$data()
      shiny::updateSelectizeInput(session, "products", choices = if (is.null(d)) NULL else product_choices(d$catalog), server = TRUE)
    })
    shiny::observeEvent(input$clear, shiny::updateSelectizeInput(session, "products", selected = character()))
    shiny::observeEvent(input$mode, {
      if (identical(input$mode, "single") && length(input$products) > 1L)
        shiny::updateSelectizeInput(session, "products", selected = tail(input$products, 1))
    })
    shiny::observeEvent(input$products, {
      if (identical(input$mode, "single") && length(input$products) > 1L)
        shiny::updateSelectizeInput(session, "products", selected = tail(input$products, 1))
    })
    output$basket <- shiny::renderUI({
      selected <- input$products
      if (!length(selected)) return(shiny::p(class = "help-copy", "Choose an item to start."))
      catalog <- state$data()$catalog
      shiny::div(class = "iq-list", lapply(selected, function(code) shiny::div(class = "iq-list-row",
        shiny::span(shiny::strong(iq_product_names(code, catalog)), shiny::tags$small(code)), iq_icon("basket", 16))))
    })
    recs <- shiny::reactive({
      a <- state$analysis()
      d <- state$data()
      if (is.null(a) || is.null(d) || !length(input$products)) return(NULL)
      criteria <- list(confidence = (input$confidence %||% 30) / 100, lift = input$lift %||% 1,
        support = (input$support %||% 0) / 100, count = input$count %||% 1, max_length = 10L)
      product_recommendations(with_stability(filter_rules(a$rules, criteria), state$holdout()), input$products, d$catalog, input$mode %||% "single")
    })
    output$cards <- shiny::renderUI({
      if (is.null(state$analysis())) return(iq_empty("Verified rules required", "Complete a five-way benchmark or choose a verified job.", "mining", "Open Mining Lab"))
      if (!length(input$products)) return(iq_empty("Your basket is empty", "Use the product selector to see evidence-based recommendations."))
      rows <- head(recs(), 6)
      if (!NROW(rows)) return(iq_empty("No matching recommendations", "Try a different basket or adjust the evidence filters."))
      shiny::div(class = "iq-product-grid", lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i]
        shiny::tags$article(class = "iq-product-card", iq_icon("bundles", 23), shiny::h3(r$product), shiny::code(r$stock_code),
          shiny::p(r$evidence), iq_badge(paste0(fmt_number(r$lift, 2), "\u00d7 lift"), "good"),
          iq_badge(paste(fmt_pct(r$support, 2), "support")), iq_status(r$stability))
      }))
    })
    bundles <- function() {
      a <- state$analysis()
      r <- recs()
      if (NROW(r)) business_insights(with_stability(a$rules[rule %in% r$rule], state$holdout()), state$data()$catalog)
    }
    bind_table(output, "recommendations", recs, "No recommendations meet the current basket and thresholds.", column_controls = TRUE)
    bind_table(output, "bundles", bundles, "Select products with matching rules to see candidate bundles.")
    bind_csv(output, "export", recs, "product-recommendations")
  })
}

mod_bundles_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Product Bundles", "Rank products purchased together and inspect the directional rules behind each bundle."),
    iq_card("Bundle criteria", iq_form(shiny::selectInput(ns("size"), "Bundle size", c("Any size" = "any", "Two products" = "two", "Three or more" = "multi")),
      shiny::selectizeInput(ns("product"), "Must contain", choices = NULL, multiple = TRUE),
      shiny::numericInput(ns("support"), "Minimum joint support (%)", 0, min = 0, max = 100, step = .1),
      shiny::numericInput(ns("count"), "Minimum baskets", 1, min = 1),
      shiny::selectInput(ns("sort"), "Rank by", c("Joint purchases" = "count", "Lift" = "lift", "Confidence" = "confidence"))),
      shiny::downloadButton(ns("export"), "Export bundles", class = "btn-outline-secondary")),
    shiny::uiOutput(ns("cards")), table_card(ns, "table", "Bundle evidence \u00b7 select a row to inspect"))
}

mod_bundles_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      d <- state$data()
      shiny::updateSelectizeInput(session, "product", choices = if (is.null(d)) NULL else product_choices(d$catalog), server = TRUE)
    })
    directional <- shiny::reactive({
      a <- state$analysis()
      if (!is.null(a)) with_stability(filter_rules(a$rules, list(confidence = 0, lift = 0, single_rhs = FALSE, max_length = 10)), state$holdout())
    })
    bundles <- shiny::reactive({
      a <- state$analysis()
      if (is.null(a)) return(NULL)
      rows <- a$itemsets[size >= 2 & support >= (input$support %||% 0) / 100 & count >= (input$count %||% 1)]
      if (identical(input$size, "two")) rows <- rows[size == 2]
      if (identical(input$size, "multi")) rows <- rows[size >= 3]
      if (length(input$product)) rows <- rows[vapply(split_keys(itemset), function(set) all(input$product %in% set), logical(1))]
      r <- directional()
      if (NROW(r)) r <- r[!duplicated(itemset), .(itemset, rule, confidence, lift, stability)]
      else r <- data.table::data.table(itemset = character(), rule = character(), confidence = numeric(), lift = numeric(), stability = character())
      rows <- merge(rows, r, by = "itemset", all.x = TRUE, sort = FALSE)
      rows[, products := iq_product_names(itemset, state$data()$catalog)]
      rows[is.na(stability), stability := "No hold-out result"]
      sort <- unique(c(input$sort %||% "count", "count", "itemset"))
      data.table::setorderv(rows, sort, ifelse(sort == "itemset", 1L, -1L), na.last = TRUE)
      rows[, .(products, size, support, count, rule, confidence, lift, stability, itemset)]
    })
    output$cards <- shiny::renderUI({
      rows <- head(bundles(), 6)
      if (!NROW(rows)) return(iq_empty("No bundles in this view", "Choose a verified configuration or loosen the bundle criteria."))
      shiny::div(class = "iq-product-grid", lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i]
        shiny::tags$article(class = "iq-product-card", iq_icon("bundles", 22), shiny::h3(r$products),
          shiny::p(sprintf("%d products \u00b7 %s joint baskets \u00b7 %s support", r$size, fmt_number(r$count), fmt_pct(r$support, 2))),
          iq_status(r$stability), shiny::p("Candidate for a bundle or adjacent placement trial."))
      }))
    })
    bind_table(output, "table", bundles, selection = "single", column_controls = TRUE)
    bind_csv(output, "export", bundles, "product-bundles")
    shiny::observeEvent(input$table_rows_selected, {
      row <- input$table_rows_selected
      b <- bundles()
      if (length(row) != 1L || row > NROW(b)) return()
      bundle <- b[row]
      r <- directional()[itemset == bundle$itemset]
      iq_show_drawer("Bundle evidence", shiny::h3(bundle$products),
        shiny::p(paste(fmt_number(bundle$count), "joint baskets \u00b7", fmt_pct(bundle$support, 2), "support")),
        if (NROW(r)) shiny::div(class = "iq-list", lapply(seq_len(nrow(r)), function(i) {
          v <- r[i]
          shiny::div(class = "iq-list-row", shiny::span(shiny::strong(v$rule), shiny::tags$small(v$stability)),
            shiny::span(shiny::strong(paste0(fmt_number(v$lift, 2), "\u00d7 lift")), shiny::tags$small(paste(fmt_pct(v$confidence), "confidence"))))
        })) else shiny::p("No directional rules are stored for this itemset."))
    })
  })
}

mod_insights_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Business Insights", "Prioritize retail experiments with evidence from real co-purchases."),
    shiny::div(class = "iq-dashboard-grid", iq_card("Opportunities to test", shiny::uiOutput(ns("highlights"))),
      iq_card("Interpret the evidence", shiny::p("These records describe co-purchase at one retailer. Test proposed placements and promotions before attributing sales changes to them."),
        shiny::p("Inventory coordination reflects joint purchase frequency. Use operational data to set reorder quantities."))),
    iq_tabs(
      bslib::nav_panel("Cross-selling", DT::DTOutput(ns("cross_sell"))),
      bslib::nav_panel("Bundles", DT::DTOutput(ns("bundles"))),
      bslib::nav_panel("Product placement", DT::DTOutput(ns("placement"))),
      bslib::nav_panel("Inventory coordination", DT::DTOutput(ns("inventory"))),
      bslib::nav_panel("Stable patterns", DT::DTOutput(ns("stable")))),
    shiny::div(class = "iq-card-grid", table_card(ns, "winners", "Measured leaders by configuration"),
      table_card(ns, "algorithm", "Algorithm choice by condition")))
}

mod_insights_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    rules <- shiny::reactive({
      a <- state$analysis()
      if (!is.null(a)) with_stability(filter_rules(a$rules, list(confidence = state$rule_confidence())), state$holdout())
    })
    candidates <- function(r) if (NROW(r)) business_insights(r, state$data()$catalog)
    binds <- list(bundles = function() candidates(rules()), cross_sell = function() {
      r <- rules()
      if (NROW(r)) candidates(r[lhs_size == 1 & rhs_size == 1])
    }, placement = function() {
      r <- candidates(rules())
      if (NROW(r)) r[, recommendation := "Test adjacent placement"][, .(products, recommendation, rule, confidence, lift, count, stability, evidence)]
    }, inventory = function() {
      r <- candidates(rules())
      if (NROW(r)) r[order(-count), .(products, rule, count, support, confidence, lift, stability, evidence)]
    }, stable = function() {
      r <- rules()
      if (NROW(r)) candidates(r[stability == "Stable"])
    })
    output$highlights <- shiny::renderUI({
      rows <- head(candidates(rules()), 3)
      if (!NROW(rows)) return(iq_empty("No opportunities yet", "Select a verified configuration with qualifying rules."))
      shiny::div(class = "iq-list", lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i]
        shiny::div(class = "iq-list-row", shiny::span(shiny::strong(r$products), shiny::tags$small(r$evidence), shiny::tags$small(r$opportunities)), iq_status(r$stability))
      }))
    })
    for (key in names(binds)) bind_table(output, key, binds[[key]], "Choose a verified configuration with qualifying rules.", column_controls = TRUE)
    findings <- shiny::reactive(algorithm_findings(state$benchmark()))
    bind_table(output, "winners", function() findings()$winners, "Complete a verified five-way comparison to rank measured results.")
    bind_table(output, "algorithm", function() findings()$advice)
  })
}
