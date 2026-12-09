IQ_KDD <- list(
  list("Selection", "Online Retail II: every invoice of a UK online gift shop, Dec 2009 to Dec 2011, split into two yearly periods."),
  list("Preprocessing", "Removed cancelled orders, returns, postage and fee lines, blank descriptions and repeated lines, as listed below."),
  list("Transformation", "Turned each invoice into a basket: the set of products bought together, ignoring quantity and price."),
  list("Data mining", "Found product combinations bought together often, with five algorithms: Apriori, ECLAT, FP-Growth, RElim and SaM."),
  list("Evaluation", "Turned combinations into “bought A, then also B” rules, scored them, timed the algorithms and checked the rules on the next year."))

mod_overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "iq-hero", shiny::div(class = "section-intro",
      shiny::div(class = "iq-hero-tag", iq_icon("basket", 15), "BasketIQ · Market basket analysis"),
      shiny::h1("Which products do customers buy together?"),
      shiny::p("A shop that knows this can suggest the right add-on, build bundles and place related items side by side. This project finds those patterns in two years of real online orders.")),
      shiny::div(class = "iq-hero-actions", iq_nav_button("recommendations", "Try product recommendations", "btn btn-primary"))),
    shiny::uiOutput(ns("metrics")),
    shiny::div(class = "iq-dashboard-grid",
      iq_card("The problem",
        shiny::p("Every invoice is a basket of products. Across tens of thousands of baskets, some products show up together far more often than chance would explain. Finding them by hand is impossible: with about 4,700 products there are over 11 million possible pairs, and billions of triples."),
        shiny::p("Association rule mining searches this space efficiently and returns rules such as “71% of baskets with the red hanging heart T-light holder also contain the white one”. The project compares five algorithms that should all find exactly the same rules, measures which is fastest and lightest, and checks whether the rules still hold a year later.")),
      iq_card("What the app shows",
        iq_facts(c("Product Recommendations", "Algorithm Benchmark", "Rule Validation"),
          c("Pick a product, see what is bought with it", "Speed, memory and scalability of the 5 algorithms", "Do 2009-10 rules still hold in 2010-11?")))),
    iq_card("How we got here: the KDD process", shiny::div(class = "iq-pipeline", lapply(seq_along(IQ_KDD), function(i) {
      shiny::div(shiny::strong(paste0(i, ". ", IQ_KDD[[i]][[1]])), shiny::span(IQ_KDD[[i]][[2]]))
    }))),
    shiny::div(class = "iq-card-grid",
      iq_card("Cleaning steps", shiny::p(class = "help-copy", "Invoice lines removed at each step, from the raw file to the lines used for mining."),
        DT::DTOutput(ns("cleaning"))),
      iq_card("Most common products", shiny::p(class = "help-copy", "Share of all baskets that contain each product."),
        shiny::uiOutput(ns("top")))),
    iq_card("Words used in this app", iq_glossary()))
}

mod_overview_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- published$dataset
    output$metrics <- shiny::renderUI(iq_metric_grid(
      kpi("Baskets", fmt_number(d$baskets), "Valid invoices after cleaning", "basket"),
      kpi("Products", fmt_number(d$products), "Distinct items sold", "bundles"),
      kpi("Date range", paste0(format(as.Date(d$raw$start), "%Y"), "–", format(as.Date(d$raw$end), "%Y")),
        paste(fmt_date(d$raw$start), "to", fmt_date(d$raw$end)), "validation"),
      kpi("Invoice lines", fmt_number(d$lines), paste("of", fmt_number(d$raw$lines), "raw lines kept"), "dataset"),
      kpi("Typical basket", paste(fmt_number(d$median_basket), "items"), "Median products per invoice", "activity")))
    output$cleaning <- DT::renderDT({
      steps <- data.table::copy(published$cleaning)[removed > 0 | step == "Original invoice lines"]
      iq_table(steps, c(step = "Step", removed = "Lines removed", remaining = "Lines left"), page = 10L, counts = c("removed", "remaining"), search = FALSE)
    })
    output$top <- shiny::renderUI({
      top <- published$top_products
      shiny::div(class = "iq-list", lapply(seq_len(nrow(top)), function(i) {
        shiny::div(class = "iq-list-row", shiny::span(shiny::strong(iq_name(top$description[i]))),
          shiny::span(shiny::strong(fmt_pct(top$support[i])), shiny::tags$small(paste(fmt_number(top$count[i]), "baskets"))))
      }))
    })
  })
}
