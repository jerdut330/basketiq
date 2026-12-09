IQ_NAV <- list(
  Explore = c(overview = "Overview", recommendations = "Product Recommendations"),
  Evaluate = c(benchmark = "Algorithm Benchmark", validation = "Rule Validation")
)

iq_icon <- function(name, size = 18L) {
  paths <- c(
    overview = "M3 3h7v8H3zM14 3h7v5h-7zM14 12h7v9h-7zM3 15h7v6H3z",
    recommendations = "M12 3l2.6 5.3 5.9.9-4.2 4.1 1 5.9-5.3-2.8-5.3 2.8 1-5.9-4.2-4.1 5.9-.9z",
    benchmark = "M4 5v15h16M8 15v-4m5 4V7m5 8V4",
    validation = "M4 6h16v14H4zM4 10h16M8 3v5m8-5v5m-8 7h3",
    dataset = "M4 6a8 3 0 1 0 16 0 8 3 0 1 0-16 0v12a8 3 0 0 0 16 0V6M4 12a8 3 0 0 0 16 0",
    basket = "M3 10h18l-2 10H5zM7 10l5-7 5 7M9 14v2m6-2v2",
    bundles = "M12 3l9 5v8l-9 5-9-5V8zM3 8l9 5 9-5m-9 5v8M7.5 5.5l9 5",
    verify = "M12 22s8-3.5 8-10V5l-8-3-8 3v7c0 6.5 8 10 8 10zM8 12l3 3 5-6",
    menu = "M4 5h16v14H4zm5 0v14", arrow = "M4 12h15m-6-6 6 6-6 6",
    moon = "M20 15a8.5 8.5 0 0 1-11-11 8.5 8.5 0 1 0 11 11z",
    activity = "M3 12h4l3-7 4 14 3-7h4", info = "M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20zm0-11v5m0-8h.01",
    chart = "M4 4v16h16M7 15l4-5 3 3 5-7", layers = "M12 3l9 5-9 5-9-5zm-9 9 9 5 9-5m-18 4 9 5 9-5",
    scale = "M3 18l6-7 4 4 7-10m-5 0h5v5")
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
      shiny::tags$link(rel = "stylesheet", href = "styles.css?v=4"),
      shiny::tags$script(src = "basketiq.js?v=4")),
    shiny::tags$a(class = "iq-skip", href = "#iq-main", "Skip to content"),
    shiny::div(class = "iq-shell",
      shiny::tags$aside(id = "iq-sidebar", class = "mba-sidebar iq-sidebar",
        shiny::div(class = "iq-brand", shiny::tags$img(src = IQ_LOGO, width = 36, height = 36, alt = ""),
          shiny::div(shiny::strong(IQ_NAME), shiny::tags$small("Market basket analysis"))),
        shiny::tags$nav(`aria-label` = "Pages", nav),
        shiny::div(class = "iq-sidebar-footer", iq_icon("dataset", 16), shiny::span("Online Retail II · 2009–2011"))),
      shiny::tags$button(type = "button", class = "iq-scrim", `aria-label` = "Close navigation", tabindex = "-1"),
      shiny::div(class = "iq-body",
        shiny::tags$header(class = "iq-header",
          shiny::div(class = "iq-header-start",
            shiny::tags$button(id = "iq-menu", type = "button", class = "iq-icon-button", title = "Toggle navigation",
              `aria-label` = "Toggle navigation", `aria-controls` = "iq-sidebar", `aria-expanded` = "true", iq_icon("menu")),
            shiny::tags$nav(class = "iq-breadcrumb", `aria-label` = "Breadcrumb", shiny::span(id = "iq-group", "Explore"),
              shiny::span(class = "iq-crumb-separator", `aria-hidden` = "true", "/"),
              shiny::strong(id = "iq-current", "Overview", `aria-current` = "page"))),
          shiny::div(class = "iq-header-end",
            shiny::tags$button(id = "iq-theme", type = "button", class = "iq-icon-button", title = "Toggle dark mode",
              `aria-label` = "Dark mode", `aria-pressed` = "false", iq_icon("moon")))),
        shiny::tags$main(id = "iq-main", tabindex = "-1", class = "iq-main",
          do.call(shiny::tabsetPanel, c(list(id = "workspaces", type = "hidden", selected = "overview"), pages))))))
}
