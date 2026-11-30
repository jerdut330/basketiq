source("global.R", local = TRUE, encoding = "UTF-8")
assert_packages(c(MBA_PACKAGES, "fim4r", "visNetwork"))
options(shiny.maxRequestSize = 70 * 1024^2)
if (!nzchar(Sys.getenv("R_USER_CACHE_DIR"))) Sys.setenv(R_USER_CACHE_DIR = make_dir(mba_path(".runtime", "cache")))
for (file in c("shell", "shared", "research_data", "market_basket", "retail", "research_lab", "validation_about", "system")) {
  source(mba_path("modules", paste0(file, ".R")), local = TRUE, encoding = "UTF-8")
}

navigation <- unlist(lapply(IQ_NAV, names), use.names = FALSE)
ui <- iq_shell(list(
  shiny::tabPanel("Overview", value = "overview", mod_dashboard_ui("overview")),
  shiny::tabPanel("Dataset Explorer", value = "dataset", mod_dataset_ui("dataset")),
  shiny::tabPanel("Market Basket Analysis", value = "basket", mod_basket_ui("basket")),
  shiny::tabPanel("Association Rules", value = "rules", mod_rules_ui("rules")),
  shiny::tabPanel("Product Recommendations", value = "recommendations", mod_recommendations_ui("recommendations")),
  shiny::tabPanel("Product Bundles", value = "bundles", mod_bundles_ui("bundles")),
  shiny::tabPanel("Business Insights", value = "insights", mod_insights_ui("insights")),
  shiny::tabPanel("Mining Lab", value = "mining", mod_mining_ui("lab")),
  shiny::tabPanel("Algorithm Comparison", value = "comparison", mod_comparison_ui("comparison")),
  shiny::tabPanel("Scalability Analysis", value = "scale", mod_scalability_ui("scale")),
  shiny::tabPanel("Itemset Verification", value = "verify", mod_verification_ui("verify")),
  shiny::tabPanel("Hold-out Validation", value = "holdout", mod_holdout_ui("holdout")),
  shiny::tabPanel("Experiment History", value = "history", mod_history_ui("history")),
  shiny::tabPanel("Export Reports", value = "exports", mod_exports_ui("exports")),
  shiny::tabPanel("Settings", value = "settings", mod_settings_ui("settings")),
  shiny::tabPanel("Methodology", value = "methodology", mod_methodology_ui("methodology"))))

completed_jobs <- function(kind, mode, data_id) {
  if (is.null(data_id)) return(character())
  root <- mba_path("results", kind, mode)
  if (!dir.exists(root)) return(character())
  folders <- list.dirs(root, full.names = TRUE, recursive = FALSE)
  paths <- file.path(folders[basename(folders) != "cache"], "result.rds")
  paths <- paths[file.exists(paths)]
  matching <- vapply(paths, function(path) {
    tryCatch(identical(jsonlite::read_json(file.path(dirname(path), "metadata.json"))$data_id, data_id), error = function(e) FALSE)
  }, logical(1))
  paths <- paths[matching]
  paths[order(file.mtime(paths), decreasing = TRUE)]
}

server <- function(input, output, session) {
  navigate <- function(page) {
    shiny::updateTabsetPanel(session, "workspaces", selected = page)
    session$sendCustomMessage("iq-page", page)
  }
  for (id in navigation) local({
    page <- id
    shiny::observeEvent(input[[paste0("nav_", page)]], navigate(page))
  })
  theme <- shiny::reactive(input$iq_theme %||% "light")
  session$userData$iq_theme <- theme
  data_path <- shiny::reactiveVal(prepared_path())
  data <- shiny::reactive({ path <- data_path(); if (!is.null(path)) readRDS(path) })
  mode <- shiny::reactive(input$mode %||% "research")
  benchmark_path <- shiny::reactiveVal(NULL)
  validation_path <- shiny::reactiveVal(NULL)
  inventory_revision <- shiny::reactiveVal(0L)
  history <- shiny::reactive({inventory_revision(); iq_experiment_history(data()$id)})
  benchmark <- shiny::reactive({
    path <- benchmark_path()
    if (is.null(path) || !file.exists(path)) return(NULL)
    b <- readRDS(path)
    if (identical(b$data_id, data()$id) && identical(b$config$mode, mode())) {
      b$path <- path
      b
    }
  })
  validation <- shiny::reactive({
    path <- validation_path()
    if (is.null(path) || !file.exists(path)) return(NULL)
    h <- readRDS(path)
    if (identical(h$data_id, data()$id) && identical(h$mode, mode())) h
  })
  selected_config <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$active_config, {
    key <- input$active_config
    if (length(key) && key %in% names(benchmark()$analysis)) selected_config(key)
  }, ignoreInit = TRUE)
  analysis <- shiny::reactive({
    key <- selected_config()
    if (!is.null(key) && nzchar(key)) benchmark()$analysis[[key]]
  })
  transactions <- shiny::reactive({
    path <- analysis()$path
    if (is.null(path)) return(NULL)
    local_path <- mba_path("data", "transactions", basename(path))
    if (file.exists(local_path)) path <- local_path
    if (file.exists(path)) readRDS(path)
  })
  rule_confidence <- shiny::reactiveVal(.3)
  job <- shiny::reactiveVal(NULL)
  running <- shiny::reactiveVal(FALSE)
  status <- shiny::reactiveVal("No job running")
  log <- shiny::reactiveVal("Start an experiment to view execution logs.")
  pending <- shiny::reactiveVal(NULL)
  activity <- shiny::reactiveVal(NULL)
  refresh_archive <- function(selected = NULL, validation_selected = NULL) {
    id <- data()$id
    paths <- completed_jobs("benchmarks", mode(), id)
    labels <- vapply(paths, iq_experiment_label, character(1))
    if (!length(selected) || !selected %in% paths) selected <- head(paths, 1L)
    shiny::updateSelectInput(session, "archive", choices = stats::setNames(paths, labels), selected = selected)
    benchmark_path(if (length(selected)) selected else NULL)
    holds <- completed_jobs("holdout", mode(), id)
    validation_path(if (length(validation_selected) && validation_selected %in% holds) validation_selected else if (length(holds)) holds[[1L]] else NULL)
  }
  refresh_history <- function() {
    inventory_revision(inventory_revision() + 1L)
    refresh_archive(benchmark_path(), validation_path())
  }
  open_experiment <- function(record) {
    selected <- list(mode = record$mode, path = record$path, kind = record$kind)
    if (!identical(selected$mode, mode())) {
      pending(selected)
      shiny::updateSelectInput(session, "mode", selected = selected$mode)
    } else if (identical(selected$kind, "holdout")) {
      refresh_archive(benchmark_path(), selected$path)
    } else {
      refresh_archive(selected$path, validation_path())
    }
    navigate(if (identical(selected$kind, "holdout")) "holdout" else "comparison")
  }
  shiny::observeEvent(list(mode(), data_path()), {
    waiting <- pending()
    if (!is.null(waiting) && identical(waiting$mode, mode())) {
      pending(NULL)
      if (identical(waiting$kind, "holdout")) refresh_archive(validation_selected = waiting$path)
      else refresh_archive(waiting$path)
    } else refresh_archive()
  }, priority = 20)
  shiny::observeEvent(input$archive, if (nzchar(input$archive)) benchmark_path(input$archive), ignoreInit = TRUE)
  shiny::observe({
    b <- benchmark()
    groups <- b$verification$configurations
    choices <- character()
    if (!is.null(groups)) {
      groups <- groups[fully_validated == TRUE][order(-fraction, support)]
      if (nrow(groups)) {
        keys <- mapply(config_key, groups$fraction, groups$support, USE.NAMES = FALSE)
        choices <- stats::setNames(keys, sprintf("%.0f%% data \u00b7 %.3g%% support", groups$fraction * 100, groups$support * 100))
        choices <- choices[choices %in% names(b$analysis)]
      }
    }
    current <- shiny::isolate(selected_config())
    selected <- if (length(current) && current %in% choices) current else head(choices, 1L)
    selected_config(if (length(selected)) unname(selected) else NULL)
    shiny::updateSelectInput(session, "active_config", choices = choices, selected = selected)
  }, priority = 10)
  start <- function(kind, method, arguments, confidence = NULL) {
    if (running()) {
      shiny::showNotification("There is already a job running in this session.", type = "warning")
      return(invisible(NULL))
    }
    execution_mode <- if (kind == "dataset") mode() else arguments$config$mode %||% mode()
    folder <- if (kind == "dataset") file.path(tempdir(), "mba-jobs", run_id()) else
      mba_path("results", if (kind == "benchmark") "benchmarks" else "holdout", execution_mode, run_id())
    make_dir(folder)
    log_file <- file.path(folder, "job.log")
    if (kind != "dataset") arguments$directory <- folder
    process <- tryCatch(start_worker(method, arguments, log_file), error = identity)
    if (inherits(process, "error")) {
      status(paste("Could not start the worker.", conditionMessage(process)))
      return(invisible(NULL))
    }
    planned <- if (kind == "benchmark") with(arguments$config, length(fractions) * length(supports) * length(algorithms) * repetitions)
      else if (kind == "holdout") length(MBA_ALGORITHMS) * arguments$config$repetitions
    job(list(kind = kind, process = process, log = log_file, cancel_file = file.path(folder, "cancel"), confidence = confidence,
      mode = execution_mode, data_path = data_path(), started = Sys.time(), planned = planned))
    activity(list(elapsed = 0, completed = 0, planned = planned, current = NULL))
    running(TRUE)
    status(switch(kind, dataset = "Preparing dataset", benchmark = "Mining experiment running", holdout = "Temporal validation running"))
    log("Starting isolated worker\u2026")
    invisible(NULL)
  }
  cancel <- function() {
    active <- job()
    if (!is.null(active) && active$process$is_alive()) {
      if (active$kind == "dataset") active$process$kill() else file.create(active$cancel_file)
      status("Cancellation requested")
    }
  }
  session$onSessionEnded(function() {
    active <- shiny::isolate(job())
    if (!is.null(active) && active$process$is_alive()) {
      if (active$kind == "dataset") active$process$kill() else file.create(active$cancel_file)
    }
  })
  shiny::observe({
    active <- job()
    if (is.null(active)) return()
    shiny::invalidateLater(500, session)
    lines <- if (file.exists(active$log)) tryCatch(suppressWarnings(readLines(active$log, encoding = "UTF-8")),
      error = function(e) character()) else character()
    if (length(lines)) log(paste(tail(lines, 80L), collapse = "\n"))
    activity(iq_progress(lines, active$planned, as.numeric(difftime(Sys.time(), active$started, units = "secs"))))
    if (active$process$is_alive()) return()
    answer <- tryCatch(active$process$get_result(), error = identity)
    job(NULL)
    running(FALSE)
    cancelled <- file.exists(active$cancel_file) || identical(shiny::isolate(status()), "Cancellation requested")
    if (inherits(answer, "error")) {
      remote <- answer$parent
      detail <- if (inherits(remote, "condition")) conditionMessage(remote) else conditionMessage(answer)
      status(if (cancelled) "Job cancelled" else paste("Job failed.", detail))
      if (!cancelled) shiny::showNotification(paste("Review the inputs and execution log.", detail), type = "error", duration = 10)
      return()
    }
    if (active$kind == "dataset") {
      data_path(answer)
    } else {
      shiny::isolate({
        inventory_revision(inventory_revision() + 1L)
        if (identical(active$mode, mode()) && identical(active$data_path, data_path())) {
          if (active$kind == "benchmark") {
            refresh_archive(answer, validation_path())
            if (!is.null(active$confidence)) rule_confidence(active$confidence)
          } else refresh_archive(benchmark_path(), answer)
        }
      })
    }
    status(if (cancelled) "Job cancelled. Completed runs were saved." else if (active$kind == "benchmark") {
      b <- readRDS(answer)
      sprintf("Mining job finished. %d of %d runs succeeded.", sum(b$runs$status == "success"), nrow(b$runs))
    } else "Job completed")
  })
  output$dataset_status <- shiny::renderUI({
    d <- data()
    shiny::div(class = "iq-dataset-chip", role = "status",
      shiny::span(class = paste("iq-dot", if (running()) "is-running" else if (is.null(d)) "is-warn")),
      if (running()) "Worker running" else if (is.null(d)) "Dataset needed" else "Online Retail II \u00b7 Ready")
  })
  output$job_status <- shiny::renderUI({
    if (!identical(status(), "No job running")) shiny::div(class = "job-banner", role = "status",
      if (running()) shiny::span(class = "running-dot") else iq_icon("activity", 15), status())
  })
  state <- list(data_path = data_path, data = data, mode = mode, benchmark = benchmark, analysis = analysis,
    holdout = validation, start = start, cancel = cancel, running = running, status = status, log = log,
    rule_confidence = rule_confidence, config_key = selected_config, transactions = transactions, theme = theme,
    history = history, refresh_history = refresh_history, open_experiment = open_experiment, activity = activity, set_mode = function(value) shiny::updateSelectInput(session, "mode", selected = value))
  mod_dashboard_server("overview", state)
  mod_dataset_server("dataset", state)
  mod_basket_server("basket", state)
  mod_rules_server("rules", state)
  mod_recommendations_server("recommendations", state)
  mod_bundles_server("bundles", state)
  mod_insights_server("insights", state)
  mod_mining_server("lab", state)
  mod_comparison_server("comparison", state)
  mod_scalability_server("scale", state)
  mod_verification_server("verify", state)
  mod_holdout_server("holdout", state)
  mod_history_server("history", state)
  mod_exports_server("exports", state)
}

shiny::shinyApp(ui, server)
