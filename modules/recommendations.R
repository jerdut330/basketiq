mod_recommendations_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Product Recommendations",
      "Pick a product to see what customers bought with it, ranked by real co-purchases across all invoices."),
    shiny::div(class = "iq-split", shiny::div(class = "iq-stick",
      iq_card("Choose a product",
        shiny::selectizeInput(ns("product"), "Product", choices = NULL,
          options = list(placeholder = "Type a product name, e.g. lunch bag")),
        shiny::sliderInput(ns("confidence"), "Only show items found in at least this share of its baskets",
          min = 0, max = 80, value = 10, step = 5, post = "%"),
        shiny::radioButtons(ns("sort"), "Rank by", c("Most likely to be bought with it (confidence)" = "confidence",
          "Strongest link compared to chance (lift)" = "lift", "Most baskets together" = "baskets_together"))),
      iq_card("How to read a recommendation", iq_glossary(c("Confidence", "Lift", "Baskets together", "Support")),
        shiny::uiOutput(ns("coverage")))),
      shiny::div(shiny::uiOutput(ns("summary")), shiny::uiOutput(ns("cards")),
        iq_card("All matches for this product", DT::DTOutput(ns("table"))))))
}

mod_recommendations_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    rules <- published$rules
    products <- unique(rules[, .(product_code, product, baskets_with_product)])[order(-baskets_with_product)]
    choices <- stats::setNames(products$product_code, iq_name(products$product))
    shiny::updateSelectizeInput(session, "product", choices = choices, selected = products$product_code[[1L]], server = TRUE)

    matches <- shiny::reactive({
      code <- input$product
      shiny::req(code)
      sort <- input$sort %||% "confidence"
      rows <- rules[product_code == code & confidence >= (input$confidence %||% 10) / 100]
      rows[order(-get(sort), -confidence)]
    })
    selected <- shiny::reactive(products[product_code == shiny::req(input$product)])

    output$summary <- shiny::renderUI({
      p <- selected()
      shiny::req(nrow(p) == 1L)
      shiny::div(class = "iq-section-head", shiny::div(
        shiny::h2(paste("Bought with", iq_name(p$product))),
        shiny::p(sprintf("%s appears in %s of %s baskets (%s). Product code %s.", iq_name(p$product),
          fmt_number(p$baskets_with_product), fmt_number(published$rules_meta$baskets),
          fmt_pct(p$baskets_with_product / published$rules_meta$baskets), p$product_code))))
    })
    output$cards <- shiny::renderUI({
      rows <- head(matches(), 6L)
      if (!nrow(rows)) return(iq_empty("No matches at this level",
        "Lower the slider to see items that are bought with this product less often."))
      shiny::div(class = "iq-product-grid", lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i]
        shiny::tags$article(class = "iq-product-card",
          shiny::tags$small(class = "iq-rank", paste0("#", i)), shiny::h3(iq_name(r$with_product)),
          shiny::p(sprintf("%s of baskets with %s also had this item. That is %s more often than chance.",
            fmt_pct(r$confidence, 0), iq_name(r$product), fmt_times(r$lift))),
          iq_badge(paste(fmt_pct(r$confidence, 0), "confidence"), "good"), iq_badge(paste(fmt_times(r$lift), "lift")),
          iq_badge(paste(fmt_number(r$baskets_together), "baskets together")))
      }))
    })
    output$table <- DT::renderDT({
      rows <- data.table::copy(matches())[, with_product := iq_name(with_product)]
      iq_table(rows, c(with_product = "Also bought", confidence = "Confidence", lift = "Lift",
        baskets_together = "Baskets together", support = "Support", with_code = "Code"),
        percent = c("confidence", "support"), times = "lift", counts = "baskets_together")
    })
    output$coverage <- shiny::renderUI({
      m <- published$rules_meta
      shiny::p(class = "help-copy", sprintf(paste("Covers the %s products that share at least %s of all baskets with",
        "another product (%s rules). Rarer pairs have too few baskets to give reliable suggestions."),
        fmt_number(m$products), fmt_pct(m$support), fmt_number(m$rules)))
    })
  })
}
