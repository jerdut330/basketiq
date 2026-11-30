IQ_ALGORITHM_COLORS <- MBA_COLORS
IQ_METHODS <- c(apriori = "Level-wise candidates with support pruning.", eclat = "Vertical transaction-ID intersections.",
  fpgrowth = "Recursive mining in a compressed pattern tree.", relim = "Recursive elimination of transaction prefixes.",
  sam = "Split-and-merge over sorted transactions.")

iq_progress <- function(lines, planned = NULL, elapsed = 0) {
  work <- grep("^\\[[0-9]+/[0-9]+\\]", lines, value = TRUE)
  done <- grep("^\\s+(success|timeout|memory_limit|cancelled|error)(\\s|$)", lines, value = TRUE)
  stage <- grep("Preparing shared transaction inputs|Evaluating .* frozen rules|Using cached measured results|Saved results to", lines, value = TRUE)
  list(elapsed = elapsed, completed = length(done), planned = planned,
    reused = any(grepl("Using cached measured results", lines, fixed = TRUE)),
    current = if (length(work) && length(work) > length(done)) tail(work, 1L) else if (length(stage)) {
      current <- tail(stage, 1L)
      if (!startsWith(current, "Preparing") || !length(done)) current
    })
}

iq_preset_paths <- function() list.files(mba_path(".runtime", "presets"), pattern = "[.]json$", full.names = TRUE)

mod_mining_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Mining Lab", "Configure exact frequent-itemset experiments and monitor isolated workers."),
    iq_section("Mining algorithms", "Choose a method for a single run or compare all five under matched settings."),
    shiny::uiOutput(ns("algorithms")),
    shiny::div(class = "iq-dashboard-grid",
      iq_card("Experiment configuration", iq_form(
        shiny::selectInput(ns("fractions"), "Dataset size", choices = c("25%" = .25, "50%" = .5, "75%" = .75, "100%" = 1), selected = .25, multiple = TRUE),
        shiny::textInput(ns("support"), "Minimum support levels (%)", "5", placeholder = "5, 2, 1, 0.5"),
        shiny::numericInput(ns("confidence"), "Initial rule confidence (%)", 30, min = 0, max = 100),
        shiny::numericInput(ns("repetitions"), "Comparison repetitions", 3L, min = 1L, max = 100L),
        shiny::numericInput(ns("min_length"), "Minimum itemset length", 1L, min = 1L, max = 10L),
        shiny::numericInput(ns("max_length"), "Maximum itemset length", 3L, min = 1L, max = 10L),
        shiny::numericInput(ns("rare"), "Rare product minimum count", 1L, min = 1L),
        shiny::numericInput(ns("timeout"), "Per-method mining timeout (s)", 60L, min = 1L),
        shiny::numericInput(ns("memory"), "RSS guard (MiB, 0 disables)", 0L, min = 0L),
        shiny::numericInput(ns("seed"), "Sampling and execution seed", 502L, min = 0L),
        shiny::numericInput(ns("dev_cap"), "Development invoice cap", 1200L, min = 1L)),
        shiny::checkboxInput(ns("force"), "Measure again when cached results exist", FALSE),
        shiny::div(class = "button-row", shiny::actionButton(ns("run"), "Run selected algorithm"),
          shiny::actionButton(ns("compare"), "Run five-way grid", class = "btn-primary"))),
      shiny::div(iq_card("Execution plan", shiny::uiOutput(ns("plan"))),
        iq_card("Saved configurations", shiny::selectInput(ns("preset"), "Choose a preset", choices = "Choose a preset"),
          shiny::actionButton(ns("load"), "Load preset"),
          shiny::div(class = "form-row", shiny::textInput(ns("preset_name"), "Save as", placeholder = "e.g. Pilot grid"),
            shiny::actionButton(ns("save"), "Save configuration", class = "btn-outline-secondary"))))),
    iq_card("Execution monitor", shiny::div(class = "button-row", shiny::uiOutput(ns("progress")),
      shiny::actionButton(ns("cancel"), "Cancel active job", class = "btn-outline-secondary")),
      shiny::tags$details(open = NA, shiny::tags$summary("Worker log"), shiny::verbatimTextOutput(ns("log")))),
    iq_card("Frequent itemsets", shiny::div(class = "form-row", shiny::selectInput(ns("run_result"), "Successful run", choices = NULL),
      shiny::downloadButton(ns("export"), "Export itemsets", class = "btn-outline-secondary")), DT::DTOutput(ns("itemsets"))))
}

mod_mining_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    method <- shiny::reactiveVal("apriori")
    for (m in names(MBA_ALGORITHMS)) local({
      key <- m
      shiny::observeEvent(input[[paste0("method_", key)]], method(key))
    })
    output$algorithms <- shiny::renderUI({
      experiments <- state$history()
      b <- state$benchmark()
      if (NROW(experiments)) experiments <- experiments[kind == "benchmarks" & mode == state$mode()]
      measured <- b$runs
      if (NROW(experiments)) {
        outcomes <- lapply(experiments$path, function(path) {
          runs <- tryCatch(data.table::fread(file.path(dirname(path), "runs.csv"), select = c("method", "status", "index")),
            error = function(e) NULL)
          if (NROW(runs)) runs[order(-index)]
        })
        measured <- data.table::rbindlist(outcomes, fill = TRUE)
      }
      shiny::div(class = "iq-algorithm-grid", lapply(names(MBA_ALGORITHMS), function(key) {
        label <- MBA_ALGORITHMS[[key]]
        last <- if (NROW(measured)) measured[method == key, status][1L]
        color <- IQ_ALGORITHM_COLORS[[label]]
        shiny::actionButton(session$ns(paste0("method_", key)), shiny::tagList(
          shiny::strong(label), shiny::p(IQ_METHODS[[key]]), iq_badge(if (key == "apriori") "Ready \u00b7 baseline" else "Ready", "good"),
          if (length(last) && !is.na(last)) shiny::p("Latest run ", iq_status(last))),
          style = paste0("--algorithm-color:", color), `aria-pressed` = if (method() == key) "true" else "false")
      }))
    })
    configuration <- function(comparison = TRUE) {
      fractions <- as.numeric(input$fractions)
      supports <- suppressWarnings(as.numeric(strsplit(trimws(input$support), "[,;[:space:]]+")[[1L]])) / 100
      benchmark_config(overrides = list(fractions = if (comparison) fractions else head(fractions, 1L),
        supports = if (comparison) supports else if (length(supports) && all(is.finite(supports))) max(supports) else supports,
        repetitions = if (comparison) input$repetitions else 1L, seed = input$seed,
        min_length = input$min_length, max_length = input$max_length, rare_count = input$rare,
        timeout_sec = input$timeout, memory_mib = input$memory, mode = state$mode(), dev_invoices = input$dev_cap,
        algorithms = if (comparison) names(MBA_ALGORITHMS) else method()))
    }
    output$plan <- shiny::renderUI({
      config <- tryCatch(configuration(), error = function(e) NULL)
      if (is.null(config)) return(iq_empty("Review the configuration", "Enter valid support thresholds and itemset bounds."))
      planned <- length(config$fractions) * length(config$supports) * config$repetitions * length(config$algorithms)
      iq_facts(c("Five-way grid", "Single run", "Itemset lengths", "Execution workspace", "Mining deadline"),
        list(paste(planned, "planned runs"),
          paste(MBA_ALGORITHMS[[method()]], "\u00b7", fmt_pct(head(as.numeric(input$fractions), 1), 0), "data \u00b7", fmt_pct(max(config$supports), 2), "support"),
          paste(config$min_length, "to", config$max_length),
          if (config$mode == "development") paste("Development \u00b7 cap", config$dev_invoices) else "Research \u00b7 full invoice pool",
          paste(config$timeout_sec, "seconds per method")))
    })
    run <- function(comparison) tryCatch({
      path <- state$data_path()
      if (is.null(path)) stop("Prepare the workbook in Dataset Explorer before starting an experiment.")
      config <- configuration(comparison)
      confidence <- one_number(input$confidence, "Initial rule confidence", 0, 100) / 100
      state$start("benchmark", "run_benchmark", list(data_path = path, config = config, force = isTRUE(input$force)), confidence)
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 8))
    shiny::observeEvent(input$run, run(FALSE))
    shiny::observeEvent(input$compare, run(TRUE))
    shiny::observeEvent(input$cancel, state$cancel())
    presets <- shiny::reactiveVal(iq_preset_paths())
    shiny::observe({
      files <- presets()
      labels <- vapply(files, function(path) tryCatch(jsonlite::read_json(path)$name, error = function(e) basename(path)), character(1))
      shiny::updateSelectInput(session, "preset", choices = c("Choose a preset" = "", stats::setNames(files, labels)))
    })
    shiny::observeEvent(input$save, tryCatch({
      name <- trimws(input$preset_name)
      if (!nzchar(name) || nchar(name) > 80) stop("Enter a preset name of up to 80 characters.")
      confidence <- one_number(input$confidence, "Initial confidence", 0, 100)
      file <- file.path(make_dir(mba_path(".runtime", "presets")), paste0(digest::digest(tolower(name), algo = "sha256"), ".json"))
      if (file.exists(file)) stop("A configuration with this name already exists.")
      write_json(list(name = name, config = configuration(), method = method(), confidence = confidence), file)
      presets(iq_preset_paths())
      shiny::showNotification("Experiment configuration saved.", type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    shiny::observeEvent(input$load, tryCatch({
      if (!length(input$preset) || !input$preset %in% presets()) stop("Select a saved configuration.")
      value <- jsonlite::read_json(input$preset, simplifyVector = TRUE)
      config <- benchmark_config(overrides = value$config)
      if (value$method %in% names(MBA_ALGORITHMS)) method(value$method)
      shiny::updateSelectInput(session, "fractions", selected = config$fractions)
      shiny::updateTextInput(session, "support", value = paste(100 * config$supports, collapse = ", "))
      numbers <- c(confidence = value$confidence, repetitions = config$repetitions, min_length = config$min_length,
        max_length = config$max_length, rare = config$rare_count, timeout = config$timeout_sec,
        memory = config$memory_mib, seed = config$seed, dev_cap = config$dev_invoices)
      for (id in names(numbers)) shiny::updateNumericInput(session, id, value = numbers[[id]])
      state$set_mode(config$mode)
      shiny::showNotification("Saved configuration loaded.", type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    output$log <- shiny::renderText(state$log())
    output$progress <- shiny::renderUI({
      activity <- state$activity()
      if (is.null(activity)) return(shiny::p(class = "help-copy", "No experiment running."))
      shiny::div(class = "progress-status", role = "status",
        shiny::span(state$status()),
        shiny::tags$small(paste(fmt_number(activity$elapsed, 1), "s elapsed")),
        if (isTRUE(activity$reused)) shiny::small("Reopened cached measurements"),
        if (length(activity$planned) && !isTRUE(activity$reused)) shiny::tagList(shiny::tags$progress(value = activity$completed, max = activity$planned,
          `aria-label` = "Completed experiment runs"), shiny::tags$small(paste(activity$completed, "of", activity$planned, "finished \u00b7",
            max(0, activity$planned - activity$completed), if (state$running()) "remaining" else "unattempted"))),
        shiny::tags$small(activity$current))
    })
    shiny::observe({
      result <- state$benchmark()
      choices <- if (is.null(result)) character() else with(result$runs[status == "success"], stats::setNames(index,
        sprintf("%s \u00b7 %.0f%% data \u00b7 %.3g%% support \u00b7 run %d", algorithm, 100 * fraction, 100 * support, repetition)))
      shiny::updateSelectInput(session, "run_result", choices = choices)
    })
    itemsets <- shiny::reactive({
      result <- state$benchmark()
      run <- suppressWarnings(as.integer(input$run_result))
      if (!is.null(result) && length(run) == 1L && !is.na(run)) {
        path <- file.path(dirname(result$path), "frequent_itemsets", sprintf("%03d.rds", run))
        if (file.exists(path)) readRDS(path)
      }
    })
    bind_table(output, "itemsets", itemsets, "Run mining and select a successful run to inspect its itemsets.", column_controls = TRUE)
    bind_csv(output, "export", itemsets, "frequent-itemsets")
  })
}

iq_benchmark_plot <- function(data, metric, axis = "algorithm", log_scale = FALSE, uncertainty = FALSE) {
  if (!NROW(data) || !metric %in% names(data) || !any(is.finite(data[[metric]]))) return(NULL)
  labels <- c(median_sec = "Median runtime (s)", median_peak_mib = "Median mining peak RSS (MiB)",
    itemset_count = "Frequent itemsets", matched_speedup = "Median paired speedup vs Apriori (\u00d7)")
  x <- data.table::copy(data)
  x[, `:=`(value = get(metric), dataset = paste0(100 * fraction, "% of invoices"),
    threshold = paste0(100 * support, "% support"), method_label = factor(algorithm, levels = rev(unname(MBA_ALGORITHMS))))]
  x[, hover := paste(algorithm, dataset, threshold, paste0(labels[[metric]], " ", formatC(value, digits = 4, format = "fg")), sep = "<br>")]
  if (axis == "algorithm") {
    p <- ggplot2::ggplot(x, ggplot2::aes(method_label, value, fill = algorithm, text = hover)) +
      ggplot2::geom_col(width = .55, na.rm = TRUE) + ggplot2::scale_fill_manual(values = IQ_ALGORITHM_COLORS) +
      ggplot2::coord_flip() + ggplot2::guides(fill = "none") + ggplot2::labs(x = NULL, y = labels[[metric]])
    if (uncertainty && metric == "median_sec") {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = min_sec, ymax = max_sec), width = .13,
        colour = "#64748B", na.rm = TRUE)
    }
    if (data.table::uniqueN(x[, .(fraction, support)]) > 1) p <- p + ggplot2::facet_wrap(ggplot2::vars(dataset, threshold))
  } else {
    x[, horizontal := if (axis == "size") fraction else support]
    if (log_scale) x[!is.finite(value) | value <= 0, value := NA_real_]
    p <- ggplot2::ggplot(x, ggplot2::aes(horizontal, value, colour = algorithm, group = algorithm, text = hover)) +
      ggplot2::geom_line(linewidth = .7, na.rm = TRUE) + ggplot2::geom_point(size = 2.5, na.rm = TRUE) +
      ggplot2::scale_colour_manual(values = IQ_ALGORITHM_COLORS) +
      ggplot2::scale_x_continuous(labels = scales::label_percent(), breaks = sort(unique(x$horizontal))) +
      ggplot2::labs(x = if (axis == "size") "Fraction of valid invoices" else "Minimum support",
        y = labels[[metric]], colour = NULL)
    if (log_scale) p <- p + ggplot2::scale_y_log10()
    facet <- if (axis == "size") x$threshold else x$dataset
    if (length(unique(facet)) > 1) {
      p <- if (axis == "size") p + ggplot2::facet_wrap(ggplot2::vars(threshold)) else p + ggplot2::facet_wrap(ggplot2::vars(dataset))
    }
  }
  p + iq_chart_theme()
}

iq_benchmark_choices <- function(session, b, state, comparison = FALSE) {
  config <- b$config
  choices <- function(x) c("All" = "all", stats::setNames(as.character(x), paste0(100 * x, "%")))
  key <- shiny::isolate(state$config_key())
  active <- if (!is.null(b) && length(key) && nzchar(key)) b$verification$configurations[
    vapply(seq_len(.N), function(i) config_key(fraction[i], support[i]) == key, logical(1))]
  frac <- if (comparison && length(config$fractions)) if (NROW(active)) active$fraction[1] else tail(config$fractions, 1) else "all"
  supp <- if (comparison && length(config$supports)) if (NROW(active)) active$support[1] else tail(config$supports, 1) else "all"
  shiny::updateSelectInput(session, "fraction", choices = choices(config$fractions), selected = frac)
  shiny::updateSelectInput(session, "support", choices = choices(config$supports), selected = supp)
  if (comparison) shiny::updateSelectInput(session, "rep", choices = c("All repetitions" = "all", seq_len(config$repetitions %||% 0)), selected = "all")
}

iq_filter_benchmark <- function(data, fraction, support, algorithms = NULL, repetition = NULL) {
  if (is.null(data) || !nrow(data)) return(data)
  if (length(fraction) && nzchar(fraction) && fraction != "all") {
    selected_fraction <- as.numeric(fraction)
    data <- data[fraction == selected_fraction]
  }
  if (length(support) && nzchar(support) && support != "all") {
    selected_support <- as.numeric(support)
    data <- data[support == selected_support]
  }
  if (!is.null(algorithms)) data <- data[data$algorithm %in% algorithms]
  if (length(repetition) && repetition != "all" && "repetition" %in% names(data)) {
    selected_repetition <- as.integer(repetition)
    data <- data[repetition == selected_repetition]
  }
  data
}

mod_comparison_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Algorithm Comparison", "Compare wall-clock runtime, attributable memory, output size, and correctness under equivalent conditions."),
    iq_card("Benchmark scope", iq_form(
      shiny::selectInput(ns("fraction"), "Dataset size", c("Loading" = "")), shiny::selectInput(ns("support"), "Minimum support", c("Loading" = "")),
      shiny::selectInput(ns("rep"), "Repetitions", c("All repetitions" = "all")),
      shiny::selectInput(ns("algorithms"), "Algorithms", unname(MBA_ALGORITHMS), selected = unname(MBA_ALGORITHMS), multiple = TRUE)),
      shiny::div(class = "button-row", shiny::downloadButton(ns("summary_csv"), "Summary CSV"),
        shiny::downloadButton(ns("runs_csv"), "Run CSV"), shiny::downloadButton(ns("verification_csv"), "Verification CSV"))),
    shiny::uiOutput(ns("metrics")),
    shiny::div(class = "iq-card-grid", chart_card(ns, "runtime", "Runtime \u00b7 min\u2013max range where available"),
      chart_card(ns, "memory", "Attributable mining peak RSS"), chart_card(ns, "speedup", "Speedup vs Apriori"),
      chart_card(ns, "items", "Frequent itemset count")),
    chart_card(ns, "variation", "Runtime variation by repetition", "320px"),
    iq_tabs(bslib::nav_panel("Summary", DT::DTOutput(ns("summary"))),
      bslib::nav_panel("Measured runs", DT::DTOutput(ns("runs"))),
      bslib::nav_panel("Correctness", DT::DTOutput(ns("correctness")), iq_nav_button("verify", "Open full verification")),
      bslib::nav_panel("Hardware and settings", shiny::verbatimTextOutput(ns("metadata")))))
}

mod_comparison_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe(iq_benchmark_choices(session, state$benchmark(), state, comparison = TRUE))
    chosen <- function(value, repetition = FALSE) {
      config <- state$benchmark()$config
      selection <- function(value, choices) {
        if (length(value) && value %in% c("all", as.character(choices))) value else tail(as.character(choices), 1L)
      }
      iq_filter_benchmark(value, selection(input$fraction, config$fractions), selection(input$support, config$supports),
        input$algorithms %||% unname(MBA_ALGORITHMS), if (repetition) input$rep)
    }
    runs <- function() chosen(state$benchmark()$runs, TRUE)
    correctness <- function() chosen(state$benchmark()$verification$table, TRUE)
    summary <- shiny::reactive({
      rows <- runs()
      if (!NROW(rows)) return(NULL)
      summary <- benchmark_summary(rows)
      verification <- correctness()
      flags <- if (NROW(verification)) verification[, .(verification = if (all(fully_validated)) "Passed" else if (any(verification %in% c("Discrepancy", "Apriori changed across repetitions"))) "Failed" else "Incomplete"),
        by = .(fraction, support, method)]
      if (NROW(flags)) summary <- merge(summary, flags, by = c("fraction", "support", "method"), all.x = TRUE, sort = FALSE)
      summary[, status := ifelse(successful == planned, "Complete", "Incomplete")]
      summary[, result := if (any(is.finite(median_sec))) ifelse(is.finite(median_sec) & median_sec == min(median_sec, na.rm = TRUE), "Fastest in view", "") else "",
        by = .(fraction, support)]
      summary
    })
    output$metrics <- shiny::renderUI({
      rows <- summary()
      if (!NROW(rows)) return(iq_empty("No benchmark results", "Open the Mining Lab to run or replay a measured experiment.", "mining", "Open Mining Lab"))
      same <- data.table::uniqueN(rows[, .(fraction, support)]) == 1L && nrow(rows) >= 2L
      exact <- same && "verification" %in% names(rows) && all(rows$verification == "Passed")
      winners <- if (exact) rows[result == "Fastest in view", algorithm]
      mem <- if (exact && all(rows$peak_observations == rows$planned)) rows[median_peak_mib == min(median_peak_mib), algorithm]
      speed <- if (exact) rows[algorithm != "Apriori" & is.finite(matched_speedup), matched_speedup]
      iq_metric_grid(kpi("Fastest algorithm", if (length(winners)) paste(winners, collapse = ", ") else "\u2014", "Lowest median in comparable view", "activity"),
        kpi("Lowest peak memory", if (length(mem)) paste(mem, collapse = ", ") else "\u2014", "Requires complete peak measurements", "layers"),
        kpi("Best paired speedup", if (length(speed)) paste0(fmt_number(max(speed), 2), "\u00d7") else "\u2014", "Median matched speedup", "scale"),
        kpi("Successful runs", fmt_number(sum(rows$successful)), paste("of", sum(rows$planned), "planned"), "mining"),
        kpi("Correctness", if (exact) "Passed" else "\u2014", if (exact) "All five methods matched" else "Select a comparable verified group", "verify"))
    })
    for (id in c("runtime", "memory", "speedup", "items")) local({
      key <- id
      metric <- c(runtime = "median_sec", memory = "median_peak_mib", speedup = "matched_speedup", items = "itemset_count")[[key]]
      bind_chart(output, key, function() iq_benchmark_plot(summary(), metric, uncertainty = key == "runtime"))
    })
    bind_chart(output, "variation", function() {
      r <- runs()
      if (!NROW(r)) return(NULL)
      r <- r[status == "success" & is.finite(elapsed_sec)]
      if (!nrow(r)) return(NULL)
      r[, config := sprintf("%.0f%% data \u00b7 %.3g%% support", fraction * 100, support * 100)]
      p <- ggplot2::ggplot(r, ggplot2::aes(repetition, elapsed_sec, colour = algorithm, text = algorithm)) +
        ggplot2::geom_point(size = 2.6) + ggplot2::scale_colour_manual(values = IQ_ALGORITHM_COLORS) +
        ggplot2::scale_x_continuous(breaks = sort(unique(r$repetition))) +
        ggplot2::labs(x = "Repetition", y = "Runtime (s)", colour = NULL) + iq_chart_theme()
      if (length(unique(r$config)) > 1) p <- p + ggplot2::facet_wrap(ggplot2::vars(config))
      p
    })
    views <- list(runs = runs, summary = summary, correctness = correctness)
    for (key in names(views)) bind_table(output, key, views[[key]], column_controls = TRUE)
    bind_csv(output, "summary_csv", summary, "algorithm-comparison")
    bind_csv(output, "runs_csv", runs, "individual-mining-runs")
    bind_csv(output, "verification_csv", correctness, "itemset-correctness")
    output$metadata <- shiny::renderText({
      result <- require_value(state$benchmark())
      jsonlite::toJSON(list(configuration = result$config, hardware = result$hardware,
        rare_item_filter = result$filter[setdiff(names(result$filter), "items")]), auto_unbox = TRUE, pretty = TRUE, na = "null")
    })
  })
}

IQ_SCALE_CHARTS <- list(runtime_size = c("median_sec", "size", "Runtime vs dataset size"),
  runtime_support = c("median_sec", "support", "Runtime vs minimum support"),
  memory_size = c("median_peak_mib", "size", "Peak memory vs dataset size"),
  memory_support = c("median_peak_mib", "support", "Peak memory vs minimum support"),
  items_support = c("itemset_count", "support", "Itemset count vs minimum support"),
  speed_size = c("matched_speedup", "size", "Speedup vs dataset size"))

mod_scalability_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Scalability Analysis", "Track runtime, memory, and output size as invoice fractions and support thresholds change."),
    iq_card("Measured series", iq_form(shiny::selectInput(ns("fraction"), "Dataset size", c("All" = "all")),
      shiny::selectInput(ns("support"), "Support threshold", c("All" = "all")),
      shiny::selectInput(ns("algorithms"), "Algorithms", unname(MBA_ALGORITHMS), selected = unname(MBA_ALGORITHMS), multiple = TRUE),
      shiny::selectInput(ns("scale"), "Vertical axis", c(Linear = "linear", Logarithmic = "log"))),
      shiny::p(class = "help-copy", "The measured job selector sets the experiment group. Points represent recorded configurations. Log scales omit nonpositive values.")),
    shiny::uiOutput(ns("metrics")),
    shiny::div(class = "iq-card-grid", lapply(names(IQ_SCALE_CHARTS), function(key) chart_card(ns, key, IQ_SCALE_CHARTS[[key]][3L]))),
    table_card(ns, "exception", "Failed, timed-out, incomplete, or missing measurements"))
}

mod_scalability_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe(iq_benchmark_choices(session, state$benchmark(), state))
    filter <- function(data) iq_filter_benchmark(data, input$fraction, input$support, input$algorithms %||% unname(MBA_ALGORITHMS))
    summary <- function() filter(state$benchmark()$summary)
    exceptions <- function() {
      r <- filter(state$benchmark()$runs)
      if (NROW(r)) r[status != "success" | !is.finite(peak_mib), .(algorithm, fraction, support, repetition, status, memory_method, message)]
    }
    output$metrics <- shiny::renderUI({
      r <- filter(state$benchmark()$runs)
      if (!NROW(r)) return(iq_empty("No measured series", "Select a benchmark in the measured job selector.", "history", "Open history"))
      iq_metric_grid(kpi("Measured runs", fmt_number(sum(r$status == "success")), paste(nrow(r), "planned"), "comparison"),
        kpi("Timed out", fmt_number(sum(r$status == "timeout")), "Reached a worker deadline", "history"),
        kpi("Other failed or incomplete", fmt_number(sum(!r$status %in% c("success", "timeout"))), "Includes unattempted configurations", "verify"),
        kpi("Missing successful-run peaks", fmt_number(sum(r$status == "success" & !is.finite(r$peak_mib))), "Mining-window memory unavailable", "layers"))
    })
    for (key in names(IQ_SCALE_CHARTS)) local({
      id <- key
      spec <- IQ_SCALE_CHARTS[[id]]
      bind_chart(output, id, function() iq_benchmark_plot(summary(), spec[1], spec[2], log_scale = identical(input$scale, "log")))
    })
    bind_table(output, "exception", exceptions, "No missing or incomplete measurements for these filters.", column_controls = TRUE)
  })
}

iq_verification_groups <- function(benchmark) {
  table <- benchmark$verification$table
  if (!NROW(table)) return(data.table::data.table())
  table[, .(status = if (all(fully_validated)) "Passed" else
    if (any(verification %in% c("Discrepancy", "Apriori changed across repetitions"))) "Failed" else
      if (any(verification %in% c("Reference", "Match", "Apriori unavailable", "error", "timeout", "cancelled", "memory_limit"))) "Incomplete" else "Not evaluated",
    repetitions = data.table::uniqueN(repetition), algorithms = data.table::uniqueN(algorithm)), by = .(fraction, support)]
}

mod_verification_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(section_intro("Itemset Verification", "Check exact itemset membership and absolute support counts against Apriori."),
    shiny::uiOutput(ns("metrics")),
    iq_card("Configuration status", shiny::div(class = "form-row",
      shiny::selectInput(ns("status"), "Status", c("All", "Passed", "Failed", "Incomplete", "Not evaluated")),
      shiny::downloadButton(ns("export"), "Export verification CSV")), DT::DTOutput(ns("groups"))),
    table_card(ns, "algorithms", "Algorithm and repetition detail"),
    iq_card("Itemset discrepancies", shiny::p(class = "help-copy", "Select a discrepancy to inspect the two counts side by side."),
      DT::DTOutput(ns("differences"))))
}

mod_verification_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    all_groups <- function() iq_verification_groups(state$benchmark())
    groups <- function() {
      x <- all_groups()
      if (NROW(x) && !identical(input$status %||% "All", "All")) x[status == input$status] else x
    }
    rows <- function() {
      b <- state$benchmark()
      g <- groups()
      if (NROW(g)) b$verification$table[g[, .(fraction, support)], on = .(fraction, support), nomatch = 0]
    }
    differences <- function() {
      d <- state$benchmark()$verification$differences
      g <- groups()
      if (NROW(d) && NROW(g)) d[g[, .(fraction, support)], on = .(fraction, support), nomatch = 0]
    }
    output$metrics <- shiny::renderUI({
      g <- all_groups()
      val <- function(x) sum(g$status %in% x)
      iq_metric_grid(kpi("Reference", "Apriori", "Canonical itemsets and counts", "rules"),
        kpi("Configurations", fmt_number(nrow(g)), "Fraction \u00d7 support", "layers"),
        kpi("Passed", fmt_number(val("Passed")), "All five matched", "verify"),
        kpi("Failed", fmt_number(val("Failed")), "Membership or count discrepancies", "activity"),
        kpi("Incomplete", fmt_number(val("Incomplete")), "Insufficient successful methods", "history"),
        kpi("Not evaluated", fmt_number(val("Not evaluated")), "No verification outcome", "comparison"))
    })
    bind_table(output, "groups", groups, "No configurations match this status.", column_controls = TRUE)
    bind_table(output, "algorithms", rows, "Run a five-way benchmark to compare itemsets.", column_controls = TRUE)
    bind_table(output, "differences", differences, "No discrepancies recorded for this view.", selection = "single", column_controls = TRUE)
    bind_csv(output, "export", rows, "itemset-correctness")
    shiny::observeEvent(input$differences_rows_selected, {
      index <- input$differences_rows_selected
      data <- differences()
      if (length(index) != 1L || index > NROW(data)) return()
      r <- data[index]
      count <- function(x) if (is.na(x)) "Itemset absent" else fmt_number(x)
      iq_show_drawer("Itemset discrepancy", shiny::p(shiny::code(r$itemset)),
        iq_metric_grid(kpi("Apriori", count(r$apriori_count), "Reference count"),
          kpi(r$algorithm, count(r$candidate_count), "Candidate count")),
        shiny::p(sprintf("%.0f%% of invoices \u00b7 %.3g%% minimum support \u00b7 repetition %d", 100 * r$fraction, 100 * r$support, r$repetition)))
    })
  })
}
