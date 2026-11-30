iq_experiment_label <- function(path) {
  id <- basename(dirname(path))
  file <- file.path(dirname(path), "label.json")
  label <- if (file.exists(file)) tryCatch(jsonlite::read_json(file)$label, error = function(e) NULL)
  if (length(label) && nzchar(label)) label else id
}

iq_experiment_history <- function(data_id) {
  if (is.null(data_id)) return(data.table::data.table())
  jobs <- list()
  for (kind in c("benchmarks", "holdout")) for (mode in c("research", "development")) {
    root <- mba_path("results", kind, mode)
    if (!dir.exists(root)) next
    folders <- list.dirs(root, full.names = TRUE, recursive = FALSE)
    for (folder in folders[!basename(folders) %in% c("cache", ".trash")]) {
      file <- file.path(folder, "metadata.json")
      result <- file.path(folder, "result.rds")
      if (!file.exists(file)) next
      meta <- tryCatch(jsonlite::read_json(file, simplifyVector = TRUE), error = function(e) NULL)
      if (!identical(meta$data_id, data_id)) next
      is_holdout <- kind == "holdout"
      run_file <- file.path(if (is_holdout) file.path(folder, "discovery") else folder, "runs.csv")
      runs <- if (file.exists(run_file)) tryCatch(data.table::fread(run_file, select = c("status", "elapsed_sec")), error = function(e) NULL)
      config <- meta$configuration
      exists <- file.exists(result)
      status <- if (!exists) "Incomplete" else if (is_holdout || (NROW(runs) && all(runs$status == "success"))) "Complete" else
        if (file.exists(file.path(folder, "cancel")) || any(runs$status == "cancelled")) "Cancelled" else "Incomplete"
      date <- file.info(if (exists) result else file)$mtime
      jobs[[length(jobs) + 1L]] <- data.table::data.table(
        id = basename(folder), path = result, kind = kind, mode = mode,
        name = iq_experiment_label(result), type = if (is_holdout) "Hold-out validation" else "Mining experiment",
        created = format(date, "%d %b %Y %H:%M"),
        sort_time = as.numeric(date),
        algorithms = paste(unname(MBA_ALGORITHMS[if (is_holdout) names(MBA_ALGORITHMS) else config$algorithms]), collapse = ", "),
        dataset_size = if (is_holdout) "100% training window" else paste(paste0(config$fractions * 100, "%"), collapse = ", "),
        support_thresholds = paste(paste0(100 * (if (is_holdout) meta$support else config$supports), "%"), collapse = ", "),
        repetitions = if (is_holdout) 1L else as.integer(config$repetitions %||% NA_integer_),
        measured_runtime_sec = if (any(is.finite(runs$elapsed_sec))) sum(runs$elapsed_sec, na.rm = TRUE) else NA_real_,
        status = status, results = if (exists) "Saved" else "Metadata only")
    }
  }
  result <- data.table::rbindlist(jobs, fill = TRUE)
  if (nrow(result)) result[order(-sort_time)] else result
}

iq_history_comparison <- function(a, b) {
  if (is.null(a) || is.null(b) || !identical(a$data_id, b$data_id) || !identical(a$config, b$config))
    stop("Choose benchmarks with identical datasets and experiment configurations.")
  columns <- c("fraction", "support", "algorithm", "successful", "median_sec", "median_peak_mib")
  keys <- c("fraction", "support", "algorithm")
  left <- a$summary[, ..columns]
  right <- b$summary[, ..columns]
  both <- merge(left, right, by = keys, suffixes = c("_first", "_second"))
  both[, runtime_change_sec := median_sec_second - median_sec_first]
  both
}

iq_archive_job <- function(record) {
  directory <- normalizePath(dirname(record$path), winslash = "/", mustWork = TRUE)
  root <- normalizePath(mba_path("results", record$kind, record$mode), winslash = "/", mustWork = TRUE)
  if (!identical(dirname(directory), root) || !identical(basename(directory), record$id))
    stop("This experiment is outside its expected results folder.")
  trash <- make_dir(file.path(root, ".trash"))
  target <- file.path(trash, record$id)
  if (file.exists(target)) stop("An experiment with that identifier is already in the deleted results folder.")
  cache_root <- mba_path("results", "benchmarks", record$mode, "cache")
  caches <- list.files(cache_root, pattern = "[.]rds$", full.names = TRUE)
  moved <- character()
  if (length(caches)) {
    paths <- vapply(caches, function(f) {
      ref <- tryCatch(readRDS(f), error = function(e) NULL)
      if (is.character(ref) && length(ref) == 1L) gsub("\\\\", "/", ref) else ""
    }, character(1))
    for (cache in caches[startsWith(paths, paste0(directory, "/"))]) {
      backup <- file.path(trash, paste0(record$id, "-", basename(cache)))
      if (!file.rename(cache, backup)) {
        for (done in moved) file.rename(file.path(trash, paste0(record$id, "-", basename(done))), done)
        stop("Could not update the experiment cache. The result was kept.")
      }
      moved <- c(moved, cache)
    }
  }
  if (!file.rename(directory, target)) {
    for (done in moved) file.rename(file.path(trash, paste0(record$id, "-", basename(done))), done)
    stop("Could not move the experiment to deleted results.")
  }
  invisible(target)
}

mod_history_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Experiment History", "Reopen recorded jobs, compare equivalent experiments, and manage the local archive."),
    iq_card("Experiments", shiny::div(class = "form-row",
      shiny::selectInput(ns("type"), "Experiment type", c("All", "Mining experiment", "Hold-out validation")),
      shiny::selectInput(ns("mode"), "Workspace", c("All" = "all", "Research" = "research", "Development" = "development"))),
      shiny::p(class = "help-copy", "Measured runtime is the sum of recorded mining windows. Select a row to inspect and manage that job."),
      DT::DTOutput(ns("jobs"))),
    shiny::div(class = "iq-dashboard-grid",
      iq_card("Selected experiment", shiny::uiOutput(ns("details")),
        shiny::uiOutput(ns("actions"))),
      iq_card("Compare compatible jobs", shiny::selectInput(ns("second"), "Compare against", choices = "Select another benchmark"),
        DT::DTOutput(ns("compare")))))
}

mod_history_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rows <- shiny::reactive({
      x <- state$history()
      if (!NROW(x)) return(x)
      if (!identical(input$type %||% "All", "All")) x <- x[type == input$type]
      if (!identical(input$mode %||% "all", "all")) x <- x[mode == input$mode]
      x
    })
    selected_path <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$jobs_rows_selected, {
      row <- input$jobs_rows_selected
      r <- rows()
      if (length(row) == 1L && row <= NROW(r)) selected_path(r$path[[row]])
    })
    selected <- shiny::reactive({
      chosen_path <- selected_path()
      if (!length(chosen_path)) return(NULL)
      x <- state$history()
      if (NROW(x)) x[path == chosen_path][1L]
    })
    valid <- function(record) NROW(record) == 1L && !is.na(record$path)
    public <- function() {
      r <- rows()
      if (NROW(r)) r[, .(name, created, mode, type, algorithms, dataset_size, support_thresholds, repetitions, measured_runtime_sec, status, results)]
    }
    bind_table(output, "jobs", public, "No stored experiments match this dataset and filter.", selection = "single", column_controls = TRUE)
    output$details <- shiny::renderUI({
      row <- selected()
      if (!valid(row)) return(iq_empty("Choose an experiment", "Select a row to inspect its saved metadata and available actions."))
      iq_facts(c("Experiment", "Recorded", "Workspace", "Settings", "Status"),
        list(row$name, row$created, row$mode, paste(row$dataset_size, "\u00b7", row$support_thresholds), iq_status(row$status)))
    })
    output$actions <- shiny::renderUI({
      r <- selected()
      if (!valid(r)) return(NULL)
      has_result <- file.exists(r$path)
      shiny::div(class = "button-row",
        if (has_result) shiny::actionButton(ns("reopen"), "Reopen", class = "btn-primary"),
        if (has_result) shiny::actionButton(ns("rerun"), "Rerun"),
        if (has_result) shiny::downloadButton(ns("export_csv"), "Export CSV", class = "btn-outline-secondary"),
        shiny::actionButton(ns("rename"), "Rename"),
        shiny::actionButton(ns("delete"), "Delete", class = "btn-outline-danger"))
    })
    shiny::observeEvent(input$reopen, {
      r <- selected()
      if (valid(r) && file.exists(r$path)) state$open_experiment(r)
    })
    shiny::observeEvent(input$rerun, tryCatch({
      r <- selected()
      if (!valid(r) || !file.exists(r$path)) stop("Select a saved experiment first.")
      path <- state$data_path()
      old <- readRDS(r$path)
      if (r$kind == "benchmarks") state$start("benchmark", "run_benchmark", list(data_path = path, config = old$config, force = TRUE))
      else {
        discovery <- file.path(dirname(r$path), "discovery", "result.rds")
        if (!file.exists(discovery)) discovery <- old$discovery
        if (length(discovery) != 1L || !file.exists(discovery)) stop("The original training configuration is unavailable.")
        config <- readRDS(discovery)$config
        state$start("holdout", "run_holdout", list(data_path = path, config = config, rule_filters = old$rule_filters, stability = old$criteria, force = TRUE))
      }
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    pending <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$rename, {
      r <- selected()
      if (!valid(r)) return()
      pending(list(path = r$path, action = "rename"))
      shiny::showModal(shiny::modalDialog(title = "Rename experiment",
        shiny::textInput(ns("label"), "Display name", value = r$name),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("rename_confirm"), "Save name", class = "btn-primary"))))
    })
    shiny::observeEvent(input$delete, {
      r <- selected()
      if (!valid(r)) return()
      pending(list(path = r$path, action = "delete"))
      shiny::showModal(shiny::modalDialog(title = "Delete experiment",
        shiny::p(paste("Move", r$name, "and its local artifacts to the deleted results folder?")),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("delete_confirm"), "Move to deleted results", class = "btn-danger"))))
    })
    confirm <- function(action) {
      value <- pending()
      if (!identical(value$action, action)) return()
      x <- state$history()
      r <- if (NROW(x)) x[path == value$path]
      if (!valid(r)) stop("This experiment is no longer available.")
      if (action == "rename") {
        label <- trimws(input$label)
        if (length(label) != 1L || !nzchar(label) || nchar(label) > 80) stop("Enter a name of up to 80 characters.")
        write_json(list(label = label), file.path(dirname(r$path), "label.json"))
      } else {
        if (state$running()) stop("Wait for the active worker to finish before deleting an experiment.")
        iq_archive_job(r)
        selected_path(NULL)
      }
      pending(NULL)
      shiny::removeModal()
      state$refresh_history()
      shiny::showNotification(if (action == "rename") "Experiment renamed." else "Experiment moved to deleted results.", type = "message")
    }
    shiny::observeEvent(input$rename_confirm, tryCatch(confirm("rename"), error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    shiny::observeEvent(input$delete_confirm, tryCatch(confirm("delete"), error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    output$export_csv <- shiny::downloadHandler(filename = function() paste0(selected()$id, ".csv"), content = function(file) {
      row <- selected()
      path <- file.path(dirname(row$path), if (row$kind == "holdout") "stability.csv" else "runs.csv")
      if (!file.exists(path) || !file.copy(path, file, overwrite = TRUE)) stop("The experiment export is unavailable.")
    })
    shiny::observe({
      r <- selected()
      x <- state$history()
      if (valid(r) && r$kind == "benchmarks" && NROW(x)) {
        config <- function(path) tryCatch(jsonlite::read_json(file.path(dirname(path), "metadata.json"),
          simplifyVector = TRUE)$configuration, error = function(e) NULL)
        x <- x[kind == "benchmarks" & mode == r$mode & path != r$path & results == "Saved"]
        reference <- config(r$path)
        if (NROW(x) && !is.null(reference)) x <- x[vapply(path, function(path) identical(config(path), reference), logical(1))]
      } else x <- data.table::data.table()
      shiny::updateSelectInput(session, "second", choices = c("Select a benchmark" = "", stats::setNames(x$path, x$name)), selected = "")
    })
    bind_table(output, "compare", function() {
      r <- selected()
      x <- state$history()
      second <- input$second
      if (!valid(r) || !length(second) || !nzchar(second) || !second %in% x$path) return(NULL)
      tryCatch(iq_history_comparison(readRDS(r$path), readRDS(second)), error = function(e)
        shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    }, "Choose two completed benchmark jobs with identical settings.", column_controls = TRUE)
  })
}

IQ_REPORT_SECTIONS <- c("Dataset overview", "Data preprocessing", "Algorithm comparison", "Runtime results", "Memory results",
  "Scalability results", "Correctness validation", "Association rules", "Product recommendations", "Hold-out validation", "Research limitations")

iq_report_table <- function(data, n = 12L) {
  if (!NROW(data)) return(shiny::p("Measured records unavailable for this selection."))
  shown <- as.data.frame(head(data, n))
  shown[] <- lapply(shown, function(column) {
    if (!is.numeric(column)) return(as.character(column))
    whole <- all(column[is.finite(column)] == trunc(column[is.finite(column)]))
    values <- if (whole) format(column, trim = TRUE, scientific = FALSE, big.mark = ",")
      else format(signif(column, 5), trim = TRUE, scientific = FALSE, big.mark = ",")
    values[is.na(column)] <- "\u2014"
    values
  })
  shiny::tagList(shiny::tags$table(
    shiny::tags$thead(shiny::tags$tr(lapply(iq_column_names(names(shown)), shiny::tags$th, scope = "col"))),
    shiny::tags$tbody(lapply(seq_len(nrow(shown)), function(i) shiny::tags$tr(lapply(shown, function(col) shiny::tags$td(col[[i]])))))),
    if (nrow(data) > n) shiny::p(sprintf("Showing %s of %s rows. Export the data table for the complete records.", fmt_number(n), fmt_number(nrow(data)))))
}

iq_report_sections <- function(dataset, benchmark, validation, analysis, sections, recommendation = NULL) {
  summary <- benchmark$summary
  rules <- if (!is.null(analysis)) filter_rules(analysis$rules)
  measures <- list(
    "Dataset overview" = function() {
      if (is.null(dataset)) return(shiny::p("Prepared dataset unavailable."))
      shiny::p(sprintf("%s raw invoice lines, %s cleaned lines, %s valid baskets, and %s distinct products.",
        fmt_number(dataset$overview$lines), fmt_number(nrow(dataset$lines)),
        fmt_number(dataset$transaction_count), fmt_number(dataset$product_count)))
    },
    "Data preprocessing" = function() iq_report_table(dataset$report),
    "Algorithm comparison" = function() iq_report_table(algorithm_findings(benchmark)$winners),
    "Runtime results" = function() iq_report_table(if (NROW(summary)) summary[, .(algorithm, fraction, support, successful, median_sec, mean_sec, sd_sec, matched_speedup)], 20),
    "Memory results" = function() iq_report_table(if (NROW(summary)) summary[, .(algorithm, fraction, support, peak_observations, planned, median_peak_mib)], 20),
    "Scalability results" = function() {
      if (is.null(benchmark)) return(shiny::p("No benchmark selected."))
      shiny::tagList(shiny::h3("Varying dataset fraction"), iq_report_table(scalability_endpoints(benchmark, "fraction")),
        shiny::h3("Varying minimum support"), iq_report_table(scalability_endpoints(benchmark, "support")))
    },
    "Correctness validation" = function() iq_report_table(iq_verification_groups(benchmark)),
    "Association rules" = function() iq_report_table(if (NROW(rules)) rules[, .(rule, support, confidence, lift, count)]),
    "Product recommendations" = function() iq_report_table(recommendation),
    "Hold-out validation" = function() {
      if (is.null(validation)) return(shiny::p("Temporal validation unavailable."))
      shiny::tagList(shiny::p(paste(fmt_number(validation$stable), "stable of", fmt_number(validation$total),
        "frozen rules \u00b7", fmt_pct(validation$rate))),
        iq_report_table(validation$table[, .(rules = .N), by = stability]))
    },
    "Research limitations" = function() shiny::p("The study covers one retailer. Seasonal assortment, wholesale ordering, itemset bounds, and hardware constrain interpretation. Association describes observed co-purchase. Retail experiments are needed for causal estimates."))
  shiny::tagList(shiny::h1(MBA_TITLE),
    shiny::p(paste("Generated", format(Sys.Date(), "%d %B %Y"))),
    shiny::p(shiny::a("Online Retail II \u00b7 Chen (2012) \u00b7 UCI Machine Learning Repository \u00b7 CC BY 4.0", href = MBA_SOURCE)),
    if (!is.null(dataset)) shiny::p("Workbook SHA-256 ", shiny::code(dataset$checksum)),
    if (!is.null(benchmark)) shiny::tagList(shiny::h2("Measured experiment configuration"),
      shiny::tags$pre(jsonlite::toJSON(benchmark$config, auto_unbox = TRUE, pretty = TRUE)),
      shiny::p(paste(benchmark$hardware$R, "\u00b7", benchmark$hardware$os, "\u00b7", benchmark$hardware$cpu))),
    lapply(intersect(IQ_REPORT_SECTIONS, sections), function(section) shiny::tags$section(shiny::h2(section), measures[[section]]())),
    shiny::h2("References"), shiny::tags$ul(
      shiny::tags$li(shiny::a("Chen (2012), Online Retail II", href = MBA_SOURCE)),
      shiny::tags$li(shiny::a("Agrawal & Srikant (1994), Fast Algorithms for Mining Association Rules", href = "https://www.vldb.org/conf/1994/P487.PDF")),
      shiny::tags$li(shiny::a("Han, Pei & Yin (2000), Mining Frequent Patterns without Candidate Generation", href = "https://doi.org/10.1145/342009.335372")),
      shiny::tags$li(shiny::a("Borgelt, Frequent Item Set Mining and Association Rule Induction for R", href = "https://borgelt.net/fim4r.html"))))
}

mod_exports_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Export Reports", "Compose a research report or download actual tables and figures from the active results."),
    shiny::div(class = "iq-split", shiny::div(
      iq_card("Research report", shiny::checkboxGroupInput(ns("sections"), "Include sections", choices = IQ_REPORT_SECTIONS, selected = IQ_REPORT_SECTIONS),
        shiny::selectizeInput(ns("product"), "Product for recommendation evidence", choices = NULL),
        shiny::div(class = "button-row", shiny::downloadButton(ns("html"), "Download HTML", class = "btn-primary"),
          shiny::downloadButton(ns("markdown"), "Full Markdown report", class = "btn-outline-secondary"))),
      iq_card("Tables", shiny::selectInput(ns("table"), "Export table",
        c("Dataset cleaning" = "cleaning", "Measured runs" = "runs", "Benchmark summary" = "summary",
          "Itemset verification" = "verification", "Frequent itemsets" = "itemsets", "Association rules" = "rules",
          "Recommendations" = "recommendations", "Hold-out outcomes" = "holdout")),
        shiny::div(class = "button-row", shiny::downloadButton(ns("csv"), "Download CSV", class = "btn-outline-secondary"),
          if (requireNamespace("writexl", quietly = TRUE)) shiny::downloadButton(ns("excel"), "Download Excel", class = "btn-outline-secondary"))),
      iq_card("Charts", shiny::selectInput(ns("chart"), "Export figure",
        c("Transaction activity" = "activity", "Benchmark runtime" = "runtime", "Peak memory" = "memory", "Strongest rules" = "rules",
          "Hold-out lift" = "lift", "Hold-out stability" = "holdout")),
        shiny::div(class = "button-row", shiny::downloadButton(ns("png"), "Download PNG", class = "btn-outline-secondary"),
          if (capabilities("cairo")) shiny::downloadButton(ns("svg"), "Download SVG", class = "btn-outline-secondary")))),
      iq_card("Report preview", shiny::uiOutput(ns("preview"), class = "iq-report-preview"))))
}

mod_exports_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      d <- state$data()
      shiny::updateSelectizeInput(session, "product", choices = if (!is.null(d)) c("Choose a product" = "", product_choices(d$catalog)), selected = "", server = TRUE)
    })
    recommendations <- shiny::reactive({
      a <- state$analysis()
      d <- state$data()
      if (is.null(a) || is.null(d) || !length(input$product) || !nzchar(input$product)) return(NULL)
      product_recommendations(with_stability(filter_rules(a$rules), state$holdout()), input$product, d$catalog, limit = 12L)
    })
    report <- function() iq_report_sections(state$data(), state$benchmark(), state$holdout(), state$analysis(), input$sections, recommendations())
    output$preview <- shiny::renderUI(report())
    output$html <- shiny::downloadHandler(filename = function() "basketiq-research-report.html", content = function(file) {
      document <- shiny::tags$html(lang = "en", shiny::tags$head(shiny::tags$meta(charset = "utf-8"),
        shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
        shiny::tags$title("BasketIQ research report"),
        shiny::tags$style(shiny::HTML(paste("body{font:15px system-ui;margin:32px auto;padding:0 24px;max-width:1150px;color:#0f172a}",
          "h2{border-bottom:1px solid #e2e8f0;padding-bottom:5px}table{border-collapse:collapse;width:100%}",
          "th,td{padding:7px 9px;border-bottom:1px solid #e2e8f0;text-align:left;font-variant-numeric:tabular-nums}",
          "pre{overflow:auto;background:#f1f5f9;padding:12px}section{overflow:auto}h1,code{overflow-wrap:anywhere}")))),
        shiny::tags$body(report()))
      writeLines(c("<!doctype html>", enc2utf8(as.character(document))), file, useBytes = TRUE)
    })
    output$markdown <- shiny::downloadHandler(filename = function() "basketiq-research-summary.md", content = function(file) {
      active <- state$analysis()
      research_report(file, state$data(), state$benchmark(), state$holdout(), if (is.null(active)) empty_rules() else filter_rules(active$rules))
    })
    table <- function() {
      b <- state$benchmark()
      a <- state$analysis()
      switch(input$table %||% "cleaning", cleaning = state$data()$report, runs = b$runs, summary = b$summary,
        verification = b$verification$table, itemsets = a$itemsets, rules = a$rules,
        recommendations = recommendations(), holdout = state$holdout()$table)
    }
    output$csv <- shiny::downloadHandler(filename = function() paste0("basketiq-", input$table, ".csv"), content = function(file) {
      write_csv(require_value(table(), "The selected table has no results."), file)
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$excel <- shiny::downloadHandler(
      filename = function() paste0("basketiq-", input$table, ".xlsx"), content = function(file) {
        writexl::write_xlsx(as.data.frame(require_value(table(), "The selected table has no results.")), file)
      })
    chart <- function() {
      d <- state$data()
      b <- state$benchmark()
      h <- state$holdout()
      a <- state$analysis()
      switch(input$chart %||% "activity", activity = if (!is.null(d)) iq_activity_plot(d$lines),
        runtime = iq_benchmark_plot(b$summary, "median_sec"), memory = iq_benchmark_plot(b$summary, "median_peak_mib"),
        rules = if (!is.null(a)) rule_plot(filter_rules(a$rules), "lift"), lift = iq_holdout_chart(h, "lift"),
        holdout = iq_holdout_chart(h, "distribution"))
    }
    for (format in c("png", "svg")) local({
      ext <- format
      output[[ext]] <- shiny::downloadHandler(filename = function() paste0("basketiq-", input$chart, ".", ext), content = function(file) {
        plot <- require_value(chart(), "The selected figure has no measured values.")
        device <- if (ext == "svg") grDevices::svg else "png"
        ggplot2::ggsave(file, plot, device = device, width = 10, height = 6, dpi = 160, bg = "white")
      })
    })
  })
}
