IQ_METHODS <- c(Apriori = "Builds combinations level by level and drops any that are too rare.",
  ECLAT = "Stores, for each product, the list of baskets it is in, and intersects those lists.",
  "FP-Growth" = "Compresses all baskets into a prefix tree and mines the tree.",
  RElim = "Repeatedly removes one product at a time and recurses on what is left.",
  SaM = "Sorts the baskets, then splits and merges them in simple arrays.")

mod_benchmark_ui <- function(id, supports) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Algorithm Benchmark",
      "Five algorithms solved the same task on the same baskets. All of them must find identical results, so the contest is about speed and memory."),
    iq_card("Setting", shiny::div(class = "form-row",
      shiny::selectInput(ns("support"), "Minimum support (how common a combination must be)",
        stats::setNames(supports, paste0(supports * 100, "% of baskets")), selected = min(supports)),
      shiny::p(class = "help-copy iq-inline-help", "Lower support means more combinations to find, so the algorithms work harder. 0.5% is the hardest setting we measured."))),
    shiny::uiOutput(ns("metrics")),
    shiny::div(class = "iq-card-grid",
      chart_card(ns, "speed", "Speed: mining time on all baskets", note = "Median of 5 runs. Shorter bars are faster."),
      chart_card(ns, "memory", "Memory: extra memory while mining", note = "Median of 5 runs. Shorter bars use less memory.")),
    chart_card(ns, "scale", "Scalability: time as the data grows from 25% to 100%", "360px",
      note = "Each line is one algorithm. A flatter line means it copes better with more data."),
    shiny::div(class = "iq-dashboard-grid",
      iq_card("Results at this setting", DT::DTOutput(ns("table"))),
      iq_card("The five algorithms", iq_glossary(source = IQ_METHODS))),
    iq_card("About these numbers", shiny::uiOutput(ns("about"))))
}

mod_benchmark_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    summary <- published$summary
    colours <- MBA_COLORS
    chosen <- shiny::reactive(as.numeric(shiny::req(input$support)))
    full <- shiny::reactive(summary[fraction == 1 & abs(support - chosen()) < 1e-9])

    output$metrics <- shiny::renderUI({
      s <- full()
      shiny::req(nrow(s))
      fastest <- s[which.min(median_sec)]
      slowest <- s[which.max(median_sec)]
      lightest <- s[which.min(median_added_mib)]
      checks <- published$correctness[abs(support - chosen()) < 1e-9]
      agree <- all(checks$fully_validated)
      iq_metric_grid(
        kpi("Fastest", fastest$algorithm, sprintf("%s s, %s faster than %s", fmt_number(fastest$median_sec, 2),
          fmt_times(slowest$median_sec / fastest$median_sec), slowest$algorithm), "activity"),
        kpi("Least memory", lightest$algorithm, paste(fmt_number(lightest$median_added_mib, 1), "MiB added"), "layers"),
        kpi("Combinations found", fmt_number(s$itemset_count[[1L]]), "Same number for every algorithm", "bundles"),
        kpi("Results agree", if (agree) "Yes, 5 of 5" else "No",
          sprintf("Checked on %s runs", fmt_number(nrow(checks))), "verify"))
    })

    bar <- function(column, label, digits) function() {
      s <- data.table::copy(full())
      if (!nrow(s)) return(NULL)
      s[, value := get(column)]
      s[, algorithm := factor(algorithm, levels = algorithm[order(-value)])]
      s[, text := paste0(algorithm, ": ", formatC(value, digits = digits, format = "f"), " ", label)]
      ggplot2::ggplot(s, ggplot2::aes(value, algorithm, fill = algorithm, text = text)) +
        ggplot2::geom_col(width = .6) + ggplot2::scale_fill_manual(values = colours, guide = "none") +
        ggplot2::labs(x = label, y = NULL) + iq_chart_theme()
    }
    bind_chart(output, "speed", bar("median_sec", "seconds", 3))
    bind_chart(output, "memory", bar("median_added_mib", "MiB", 1))
    bind_chart(output, "scale", function() {
      s <- summary[abs(support - chosen()) < 1e-9]
      s[, text := paste0(algorithm, " on ", fraction * 100, "% of baskets: ", formatC(median_sec, digits = 3, format = "f"), " s")]
      ggplot2::ggplot(s, ggplot2::aes(fraction, median_sec, colour = algorithm, group = algorithm, text = text)) +
        ggplot2::geom_line(linewidth = .9) + ggplot2::geom_point(size = 2.2) +
        ggplot2::scale_colour_manual(values = colours) +
        ggplot2::scale_x_continuous(breaks = c(.25, .5, .75, 1), labels = scales::label_percent()) +
        ggplot2::labs(x = "Share of the baskets used", y = "Mining time (seconds)", colour = NULL) + iq_chart_theme()
    })
    output$table <- DT::renderDT({
      s <- data.table::copy(full())[order(median_sec)]
      s[, `:=`(median_sec = round(median_sec, 3), median_added_mib = round(median_added_mib, 1),
        relative = round(median_sec / min(median_sec), 1))]
      iq_table(s, c(algorithm = "Algorithm", median_sec = "Time (s)", relative = "Times slower than fastest",
        median_added_mib = "Memory added (MiB)", itemset_count = "Combinations", successful = "Runs"),
        counts = "itemset_count", search = FALSE)
    })
    output$about <- shiny::renderUI({
      m <- published$benchmark_meta
      shiny::tagList(iq_glossary(c("Support", "Mining time", "Memory added")),
        shiny::p(class = "help-copy", sprintf(paste("Measured on %s with %s GiB of RAM, one thread per run, R %s.",
          "Every algorithm ran 5 times at each of 4 data sizes and 4 support levels (%s runs in total), each in a fresh R process.",
          "Very small times (under 0.05 s) are close to measurement noise, so differences there do not mean much."),
          m$hardware$cpu, fmt_number(m$hardware$ram_gib, 0), sub("^R version ([^ ]+).*", "\\1", m$hardware$R),
          fmt_number(nrow(published$correctness)))))
    })
  })
}
