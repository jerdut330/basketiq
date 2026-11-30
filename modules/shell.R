source(mba_path("config", "branding.R"), local = TRUE)
IQ_NAV <- list(
  Workspace = c(overview = "Overview", dataset = "Dataset Explorer"),
  "Retail Intelligence" = c(basket = "Market Basket Analysis", rules = "Association Rules",
    recommendations = "Product Recommendations", bundles = "Product Bundles", insights = "Business Insights"),
  "Research Lab" = c(mining = "Mining Lab", comparison = "Algorithm Comparison", scale = "Scalability Analysis",
    verify = "Itemset Verification", holdout = "Hold-out Validation"),
  System = c(history = "Experiment History", exports = "Export Reports", settings = "Settings", methodology = "Methodology")
)

iq_icon <- function(name, size = 18L) {
  paths <- c(
    overview = "M3 3h7v8H3zM14 3h7v5h-7zM14 12h7v9h-7zM3 15h7v6H3z",
    dataset = "M4 6a8 3 0 1 0 16 0 8 3 0 1 0-16 0v12a8 3 0 0 0 16 0V6M4 12a8 3 0 0 0 16 0",
    basket = "M3 10h18l-2 10H5zM7 10l5-7 5 7M9 14v2m6-2v2",
    rules = "M8 5h13M8 12h13M8 19h13M3 5h1M3 12h1M3 19h1",
    recommendations = "M12 3l2.6 5.3 5.9.9-4.2 4.1 1 5.9-5.3-2.8-5.3 2.8 1-5.9-4.2-4.1 5.9-.9z",
    bundles = "M12 3l9 5v8l-9 5-9-5V8zM3 8l9 5 9-5m-9 5v8M7.5 5.5l9 5",
    insights = "M9 18h6m-5 3h4m-6-6a6 6 0 1 1 8 0l-1 1H9z",
    mining = "M9 3h6m-5 0v6L4 18a2 2 0 0 0 2 3h12a2 2 0 0 0 2-3l-6-9V3M8 15h8",
    comparison = "M4 5v15h16M8 15v-4m5 4V7m5 8V4",
    scale = "M3 18l6-7 4 4 7-10m-5 0h5v5",
    verify = "M12 22s8-3.5 8-10V5l-8-3-8 3v7c0 6.5 8 10 8 10zM8 12l3 3 5-6",
    holdout = "M4 6h16v14H4zM4 10h16M8 3v5m8-5v5m-8 7h3",
    history = "M3 12a9 9 0 1 1 3 6.7M3 12V6m0 6h6m3-5v6l4 2",
    exports = "M12 3v12m-4-4 4 4 4-4M4 16v5h16v-5",
    settings = "M4 7h16M4 17h16M8 4v6m8 4v6",
    methodology = "M4 4h7a3 3 0 0 1 3 3v14a4 4 0 0 0-4-3H4zM14 7a3 3 0 0 1 3-3h3v14h-3a4 4 0 0 0-3 3",
    menu = "M4 5h16v14H4zm5 0v14", arrow = "M4 12h15m-6-6 6 6-6 6",
    moon = "M20 15a8.5 8.5 0 0 1-11-11 8.5 8.5 0 1 0 11 11z",
    search = "M10.5 4a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13zm4.5 11 5 5",
    close = "M6 6l12 12M18 6 6 18",
    activity = "M3 12h4l3-7 4 14 3-7h4", info = "M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20zm0-11v5m0-8h.01",
    chart = "M4 4v16h16M7 15l4-5 3 3 5-7", layers = "M12 3l9 5-9 5-9-5zm-9 9 9 5 9-5m-18 4 9 5 9-5")
  path <- if (name %in% names(paths)) paths[[name]] else paths[["chart"]]
  htmltools::tag("svg", list(width = size, height = size, viewBox = "0 0 24 24", fill = "none",
    stroke = "currentColor", `stroke-width` = 1.7, `stroke-linecap` = "round", `stroke-linejoin` = "round",
    `aria-hidden` = "true", htmltools::tag("path", list(d = path))))
}

iq_nav_button <- function(page, label, class = "btn btn-outline-secondary") {
  shiny::tags$button(type = "button", class = class, `data-iq-page` = page, label, iq_icon("arrow", 16))
}


iq_shell <- function(pages) {
  nav <- lapply(names(IQ_NAV), function(group) {
    links <- IQ_NAV[[group]]
    shiny::div(class = "iq-nav-group", shiny::div(class = "iq-nav-caption", group),
      lapply(names(links), function(page) shiny::actionLink(paste0("nav_", page),
        shiny::tagList(iq_icon(page), shiny::span(links[[page]])), class = "iq-nav-link",
        title = links[[page]], `aria-label` = links[[page]], `data-group` = group)))
  })
  bslib::page_fluid(title = IQ_NAME, lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#2563EB", base_font = bslib::font_collection("Inter", "Segoe UI", "system-ui", "sans-serif")),
    shiny::tags$head(shiny::tags$meta(name = "description", content = IQ_DESCRIPTION), shiny::tags$link(rel = "icon", href = IQ_LOGO, type = "image/svg+xml"),
      shiny::tags$link(rel = "stylesheet", href = "styles.css?v=3"),
      shiny::tags$script(src = "basketiq.js?v=3")),
    shiny::tags$a(class = "iq-skip", href = "#iq-main", "Skip to content"),
    shiny::div(class = "iq-shell",
      shiny::tags$aside(id = "iq-sidebar", class = "mba-sidebar iq-sidebar",
        shiny::div(class = "iq-brand", shiny::tags$img(src = IQ_LOGO, width = 36, height = 36, alt = ""),
          shiny::div(shiny::strong(IQ_NAME), shiny::tags$small("Retail intelligence"))),
        shiny::tags$nav(`aria-label` = "Workspace navigation", nav),
        shiny::div(class = "iq-sidebar-footer", iq_icon("dataset", 16), shiny::span("Online Retail II"))),
      shiny::tags$button(type = "button", class = "iq-scrim", `aria-label` = "Close navigation", tabindex = "-1"),
      shiny::div(class = "iq-body",
        shiny::tags$header(class = "iq-header",
          shiny::div(class = "iq-header-start",
            shiny::tags$button(id = "iq-menu", type = "button", class = "iq-icon-button", title = "Toggle navigation",
              `aria-label` = "Toggle navigation", `aria-controls` = "iq-sidebar", `aria-expanded` = "true", iq_icon("menu")),
            shiny::tags$nav(class = "iq-breadcrumb", `aria-label` = "Breadcrumb", shiny::span(id = "iq-group", "Workspace"),
              shiny::span(class = "iq-crumb-separator", `aria-hidden` = "true", "/"),
              shiny::strong(id = "iq-current", "Overview", `aria-current` = "page"))),
          shiny::div(class = "iq-header-end",
            shiny::uiOutput("dataset_status", class = "iq-header-dataset"),
            shiny::tags$button(id = "iq-search", type = "button", class = "iq-search-button", iq_icon("search", 16),
              shiny::span("Find a page"), `aria-label` = "Find a page"),
            shiny::tags$button(id = "iq-theme", type = "button", class = "iq-icon-button", title = "Toggle theme",
              `aria-label` = "Dark mode", `aria-pressed` = "false", iq_icon("moon")),
            shiny::tags$button(type = "button", class = "btn btn-primary iq-header-export", `data-iq-page` = "exports",
              iq_icon("exports", 16), shiny::span("Export")))),
        shiny::tags$main(id = "iq-main", tabindex = "-1", class = "iq-main",
          shiny::div(class = "iq-context",
            shiny::selectInput("mode", "Workspace", c("Research" = "research", "Development" = "development")),
            shiny::selectInput("archive", "Measured job", choices = NULL),
            shiny::selectInput("active_config", "Verified configuration", choices = NULL)),
          shiny::uiOutput("job_status"),
          do.call(shiny::tabsetPanel, c(list(id = "workspaces", type = "hidden", selected = "overview"), pages))))),
    shiny::tags$dialog(id = "iq-search-dialog", `aria-labelledby` = "iq-search-heading",
      shiny::div(class = "iq-dialog-head", shiny::h2(id = "iq-search-heading", "Find a page"),
        shiny::tags$button(type = "button", class = "iq-icon-button", `data-iq-close` = "", `aria-label` = "Close", iq_icon("close"))),
      shiny::tags$input(id = "iq-query", class = "form-control", type = "search", placeholder = "Search workspace pages", `aria-label` = "Search pages"),
      shiny::div(id = "iq-search-results"),
      shiny::p(id = "iq-search-empty", class = "help-copy", hidden = NA, "No pages match your search.")))
}

iq_empty <- function(title, detail, page = NULL, action = NULL) {
  shiny::div(class = "iq-empty", iq_icon("layers", 24), shiny::strong(title), shiny::p(detail),
    if (!is.null(page)) iq_nav_button(page, action, "btn btn-sm btn-outline-primary"))
}

iq_badge <- function(label, tone = "neutral") shiny::span(class = paste("iq-badge", paste0("iq-badge-", tone)), label)

iq_status <- function(value) {
  tone <- if (grepl("^(Stable|Passed|Match|Reference|success|Ready|Complete)$", value, ignore.case = TRUE)) "good" else
    if (grepl("fail|error|discrepan|unstable|mismatch|timeout|memory.limit", value, ignore.case = TRUE)) "bad" else
    if (grepl("incomplete|cancel|unavailable|unevaluable|not.run", value, ignore.case = TRUE)) "warn" else "neutral"
  iq_badge(value, tone)
}

iq_section <- function(title, subtitle = NULL, action = NULL) {
  shiny::div(class = "iq-section-head", shiny::div(shiny::h2(title), if (!is.null(subtitle)) shiny::p(subtitle)), action)
}

iq_metric_grid <- function(...) shiny::div(class = "metric-grid", ...)
iq_form <- function(...) shiny::div(class = "settings-grid", ...)
iq_card <- function(title, ..., class = NULL) bslib::card(class = class, bslib::card_header(title), bslib::card_body(..., fillable = FALSE, fill = FALSE))

iq_tabs <- function(...) {
  bslib::navset_card_tab(..., wrapper = function(...) bslib::card_body(..., fillable = FALSE, fill = FALSE))
}

mod_settings_ui <- function(id) {
  shiny::tagList(section_intro("Settings", "Manage the display preferences for this browser."),
    iq_card("Appearance", shiny::p("Theme and sidebar preferences are saved in this browser."),
      shiny::div(class = "button-row",
        shiny::tags$button(type = "button", class = "btn btn-outline-secondary", `data-iq-theme` = "light", "Light"),
        shiny::tags$button(type = "button", class = "btn btn-outline-secondary", `data-iq-theme` = "dark", "Dark"),
        shiny::tags$button(type = "button", class = "btn btn-outline-secondary", `data-iq-theme` = "system", "Follow system"))),
    iq_card("Current workspace", shiny::p("Use the workspace, measured job, and verified configuration selectors at the top to change the active analysis."),
      iq_nav_button("history", "Experiment history")))
}
