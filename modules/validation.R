IQ_RESULT_COLORS <- c("Held up" = "#059669", "Weakened" = "#D97706", "Not enough data" = "#64748B")

mod_validation_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Rule Validation",
      "Rules were found using only the first year of orders, then frozen and checked against the second year. A rule that holds up is a pattern, not a fluke."),
    shiny::uiOutput(ns("timeline")), shiny::uiOutput(ns("metrics")),
    iq_card("What counts as “held up”", shiny::uiOutput(ns("criteria"))),
    shiny::div(class = "iq-card-grid",
      chart_card(ns, "confidence", "Confidence: first year vs second year",
        note = "Each dot is one rule. Dots on the dashed line kept exactly the same confidence; dots below it got weaker."),
      chart_card(ns, "lift", "Lift: first year vs second year",
        note = "Both axes use a log scale because lift ranges from about 1× to over 100×.")),
    iq_card("Every frozen rule", shiny::div(class = "form-row",
        shiny::selectInput(ns("result"), "Show", c("All rules" = "All", "Held up", "Weakened", "Not enough data"))),
      DT::DTOutput(ns("table"))))
}

mod_validation_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    h <- published$holdout
    meta <- published$holdout_meta
    output$timeline <- shiny::renderUI({
      dates <- meta$dates
      counts <- c(training = meta$training_stats$transactions, holdout = meta$holdout_stats$transactions)
      shiny::div(class = "iq-timeline", lapply(seq_len(nrow(dates)), function(i) {
        train <- dates$period[[i]] == "training"
        shiny::div(shiny::strong(if (train) "1. Find the rules: 2009-10" else "2. Check them: 2010-11"),
          shiny::span(paste(fmt_date(dates$start_selected[[i]]), "to", fmt_date(dates$end_selected[[i]]))),
          shiny::p(class = "help-copy", paste(fmt_number(counts[[dates$period[[i]]]]), "baskets")))
      }))
    })
    output$metrics <- shiny::renderUI({
      n <- function(label) sum(h$result == label)
      iq_metric_grid(
        kpi("Rules found in 2009-10", fmt_number(nrow(h)), sprintf("Support ≥ %s, confidence ≥ %s", fmt_pct(meta$support, 0),
          fmt_pct(meta$rule_filters$confidence, 0)), "recommendations"),
        kpi("Held up in 2010-11", fmt_pct(n("Held up") / nrow(h), 0), paste(fmt_number(n("Held up")), "rules"), "verify"),
        kpi("Weakened", fmt_number(n("Weakened")), "Fell below the bar in 2010-11", "activity"),
        kpi("Not enough data", fmt_number(n("Not enough data")), "A product was not sold in 2010-11", "layers"))
    })
    output$criteria <- shiny::renderUI({
      c <- meta$criteria
      shiny::tagList(shiny::p(sprintf(paste("A rule “if a basket has A, it also has B” held up when, in the 2010-11 baskets,",
          "A and B were together in at least %s of all baskets (support), B was in at least %s of the baskets with A (confidence),",
          "and they were bought together more often than chance (lift above %s)."),
          fmt_pct(c$support, 1), fmt_pct(c$confidence, 0), c$lift)),
        shiny::p(class = "help-copy", "Rules with two products on the “if” side are included. Products bought in only one of the two years can not be checked and are counted as “not enough data”."))
    })
    rows <- shiny::reactive({
      if (identical(input$result %||% "All", "All")) h else h[result == input$result]
    })
    scatter <- function(metric, log = FALSE) function() {
      d <- data.table::copy(h)[, `:=`(x = get(paste0("training_", metric)), y = get(paste0("holdout_", metric)))]
      d <- d[is.finite(x) & is.finite(y) & (!log | (x > 0 & y > 0))]
      d[, text := paste0(iq_name(if_bought), " → ", iq_name(then_bought), "<br>", result)]
      p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = result, text = text)) +
        ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#64748B") +
        ggplot2::geom_point(alpha = .6, size = 1.8) + ggplot2::scale_colour_manual(values = IQ_RESULT_COLORS) +
        ggplot2::labs(x = "2009-10", y = "2010-11", colour = NULL) + iq_chart_theme()
      if (log) p + ggplot2::scale_x_log10() + ggplot2::scale_y_log10()
      else p + ggplot2::scale_x_continuous(labels = scales::label_percent()) + ggplot2::scale_y_continuous(labels = scales::label_percent())
    }
    bind_chart(output, "confidence", scatter("confidence"))
    bind_chart(output, "lift", scatter("lift", log = TRUE))
    output$table <- DT::renderDT({
      d <- data.table::copy(rows())[, `:=`(if_bought = iq_name(if_bought), then_bought = iq_name(then_bought))]
      iq_table(d, c(if_bought = "If a basket has", then_bought = "it also has", training_confidence = "Confidence 2009-10",
        holdout_confidence = "Confidence 2010-11", training_lift = "Lift 2009-10", holdout_lift = "Lift 2010-11",
        holdout_count = "Baskets together 2010-11", result = "Result"),
        percent = c("training_confidence", "holdout_confidence"), times = c("training_lift", "holdout_lift"), counts = "holdout_count")
    })
  })
}
