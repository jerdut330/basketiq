section_intro <- function(title, subtitle) {
  shiny::div(class = "section-intro", shiny::h1(title), shiny::p(subtitle))
}

table_card <- function(ns, id, title) {
  iq_card(title, DT::DTOutput(ns(id)))
}

chart_card <- function(ns, id, title, height = "305px") {
  bslib::card(full_screen = TRUE,
    bslib::card_header(shiny::div(class = "chart-header", shiny::span(title),
      shiny::downloadLink(ns(paste0(id, "_png")), "PNG", class = "chart-download",
        `aria-label` = paste("Download", title, "as PNG")))),
    bslib::card_body(shiny::div(role = "group", `aria-label` = title, plotly::plotlyOutput(ns(id), height = height))))
}

kpi <- function(label, value, caption = NULL, icon = "chart", tooltip = caption) {
  shiny::div(class = "metric-card", title = tooltip,
    shiny::div(class = "metric-top", shiny::span(class = "metric-label", label),
      shiny::span(class = "metric-icon", iq_icon(icon, 15))),
    shiny::div(class = "metric-value", value),
    if (!is.null(caption)) shiny::div(class = "metric-caption", caption))
}

fmt_number <- function(value, digits = 0L) {
  if (!length(value) || is.na(value)) return("\u2014")
  formatC(value, digits = digits, format = "f", big.mark = ",")
}

fmt_pct <- function(value, digits = 1L) {
  if (!length(value) || is.na(value)) "\u2014" else paste0(fmt_number(value * 100, digits), "%")
}

require_value <- function(value, empty = "No measured results. Run an experiment in Mining Lab.") {
  shiny::validate(shiny::need(!is.null(value), empty))
  value
}

iq_column_names <- function(names) {
  readable <- gsub("_", " ", names, fixed = TRUE)
  readable <- paste0(toupper(substr(readable, 1, 1)), substring(readable, 2))
  labels <- c(lhs = "Antecedent", rhs = "Consequent", stock_code = "StockCode",
    count = "Transactions", fraction = "Dataset size", peak_mib = "Peak RSS (MiB)",
    elapsed_sec = "Runtime (s)", median_sec = "Median runtime (s)", mean_sec = "Mean runtime (s)",
    sd_sec = "Runtime SD (s)", median_peak_mib = "Median peak RSS (MiB)", matched_speedup = "Speedup vs Apriori",
    min_sec = "Minimum runtime (s)", max_sec = "Maximum runtime (s)")
  known <- names %in% names(labels)
  readable[known] <- labels[names[known]]
  readable
}

bind_table <- function(output, id, data, empty = "No results match this view.", page = 10L, selection = "none",
                       column_controls = FALSE, percentage = TRUE, row_filter = "none", widths = FALSE) {
  force(data)
  force(empty)
  output[[id]] <- DT::renderDT({
    table <- require_value(data(), empty)
    shiny::validate(shiny::need(nrow(table) > 0, empty))
    display <- as.data.frame(table)
    conviction <- grep("(^|_)conviction$", names(display))
    for (i in conviction) {
      values <- display[[i]]
      display[[i]] <- ifelse(is.na(values), "Undefined", ifelse(is.infinite(values), ifelse(values > 0, "Inf", "-Inf"),
                           formatC(values, digits = 5L, format = "f")))
    }
    real_columns <- names(display)
    col_defs <- list()
    if (length(conviction)) col_defs[[length(col_defs) + 1L]] <- list(targets = conviction - 1L, render = DT::JS(
      "function(data, type) { if (type !== 'sort' && type !== 'type') return data; if (data === 'Inf') return Number.MAX_VALUE; if (data === '-Inf') return -Number.MAX_VALUE; return data === 'Undefined' ? null : Number(data); }"))
    measures <- which(grepl("(^|_)lift$", real_columns) & vapply(display, is.numeric, logical(1)))
    statuses <- which(real_columns %in% c("status", "stability", "verification"))
    if (length(statuses)) col_defs[[length(col_defs) + 1L]] <- list(targets = statuses - 1L, render = DT::JS(
      "function(data,type) { if(type!=='display'||!data)return data; const x=String(data), tone=/^(stable|success|pass(ed)?|reference|match|complete)$/i.test(x)?'good':/fail|error|discrep|unstable|mismatch|timeout|memory.limit/i.test(x)?'bad':/incomplete|cancel|unavailable|unevaluable|not.run/i.test(x)?'warn':'neutral'; return '<span class=\"iq-badge iq-badge-'+tone+'\">'+x+'</span>'; }"))
    tips <- c(Support = "Share of baskets containing both sides", Confidence = "Share of antecedent baskets with the consequent",
      Lift = "Confidence divided by consequent prevalence", Leverage = "Joint support minus the support expected under independence",
      Conviction = "Expected versus observed rule failures under independence")
    headers <- DT::JS(paste0("function(){const tips=", jsonlite::toJSON(as.list(tips), auto_unbox = TRUE),
      ";this.api().columns().every(function(){const h=this.header(), t=tips[h.textContent.trim()]; if(t)h.title=t;});}"))
    resize <- if (widths) DT::JS(
      "function(table){table.columns().every(function(){const col=this, h=col.header(); const grip=document.createElement('button'); grip.type='button'; grip.className='iq-column-grip'; grip.title='Resize column'; grip.setAttribute('aria-label','Resize '+h.textContent); h.append(grip); const set=w=>{ h.style.width=Math.max(60,w)+'px'; h.style.minWidth=h.style.width; const body=col.nodes().toArray(); body.forEach(td=>{td.style.minWidth=h.style.width;}); }; const width=()=>h.getBoundingClientRect().width; grip.addEventListener('click',e=>e.stopPropagation()); grip.addEventListener('keydown',e=>{if(e.key==='ArrowRight'||e.key==='ArrowLeft'){e.preventDefault();e.stopPropagation();set(width()+(e.key==='ArrowRight'?16:-16));}}); grip.addEventListener('pointerdown',e=>{e.preventDefault();e.stopPropagation();const x=e.clientX,w=width();grip.setPointerCapture(e.pointerId);grip.onpointermove=m=>set(w+m.clientX-x);grip.onpointerup=()=>grip.onpointermove=null;}); });}")
    table_callback <- if (is.null(resize)) "" else paste0("(", resize, ")(table);")
    if (identical(selection, "single")) {
      table_callback <- paste0(table_callback, "
        const addKeys = () => $(table.rows({page:'current'}).nodes()).attr('tabindex', '0');
        table.on('draw.dt', addKeys);
        addKeys();
        $(table.table().body()).on('keydown', 'tr', function(e) {
          if (e.target === this && (e.key === 'Enter' || e.key === ' ')) {
            e.preventDefault();
            $(this).children('td').first().trigger($.Event('mousedown',{which:1}));
          }
        });")
    }
    widget <- DT::datatable(display, rownames = FALSE, selection = selection, colnames = iq_column_names(real_columns),
      filter = row_filter, extensions = if (column_controls) "Buttons" else character(),
      callback = DT::JS(paste0(table_callback, "return table;")),
      options = list(pageLength = page, scrollX = TRUE, autoWidth = FALSE, searchDelay = 350, order = list(),
        dom = if (column_controls) "<'iq-dt-tools'Blf>rt<'iq-dt-footer'ip>" else "<'iq-dt-tools'lf>rt<'iq-dt-footer'ip>", buttons = list("colvis"),
        lengthMenu = c(5, 10, 25, 50), columnDefs = col_defs, initComplete = headers,
        language = list(search = "Search records", emptyTable = empty)))
    proportions <- grep("(^|_)(support|confidence|fraction)$", real_columns, value = TRUE)
    proportions <- proportions[vapply(display[proportions], is.numeric, logical(1))]
    if (percentage && length(proportions)) widget <- DT::formatPercentage(widget, proportions, digits = 2L)
    if (length(measures)) {
      lift <- real_columns[measures]
      widget <- DT::formatCurrency(widget, lift, currency = "\u00d7", before = FALSE, digits = 2)
      widget <- DT::formatStyle(widget, lift, color = DT::styleInterval(c(1 - .Machine$double.eps, 1),
        c("var(--iq-warn)", "var(--iq-secondary)", "var(--iq-good)")), fontWeight = 650)
    }
    rounded <- grep("(^|_)(leverage|sec|mib|speedup)$", real_columns, value = TRUE)
    rounded <- rounded[vapply(display[rounded], is.numeric, logical(1))]
    if (length(rounded)) widget <- DT::formatRound(widget, rounded, digits = 4L)
    if ("result" %in% real_columns) widget <- DT::formatStyle(widget, "result",
      color = DT::styleEqual("Fastest in view", "var(--iq-accent)"), fontWeight = 680)
    widget
  }, server = TRUE)
}

iq_chart_theme <- function() {
  ggplot2::theme_minimal(base_size = 12, base_family = "sans") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e2e8f0", linewidth = .35),
      text = ggplot2::element_text(colour = "#334155"), axis.text = ggplot2::element_text(colour = "#475569"),
      legend.position = "bottom", plot.margin = ggplot2::margin(8, 10, 8, 8))
}

iq_plotly <- function(plot, dark = FALSE, name = "chart") {
  text <- if (dark) "#cbd5e1" else "#475569"
  family <- "Inter, Segoe UI, Arial, sans-serif"
  grid <- if (dark) "#253044" else "#e2e8f0"
  widget <- suppressWarnings(plotly::plotly_build(plotly::ggplotly(plot, dynamicTicks = FALSE)))
  axes <- grep("^[xy]axis[0-9]*$", names(widget$x$layout), value = TRUE)
  for (axis in axes) {
    current <- widget$x$layout[[axis]]
    current$gridcolor <- grid
    current$zerolinecolor <- grid
    current$linecolor <- grid
    current$tickfont <- utils::modifyList(current$tickfont %||% list(), list(color = text, size = 11, family = family))
    if (is.list(current$title)) current$title$font <- utils::modifyList(current$title$font %||% list(), list(color = text, family = family))
    widget$x$layout[[axis]] <- current
  }
  widget$x$layout$annotations <- lapply(widget$x$layout$annotations, function(item) {
    item$font <- utils::modifyList(item$font %||% list(), list(color = text, family = family))
    item
  })
  has_legend <- !identical(widget$x$layout$showlegend, FALSE) &&
    any(vapply(widget$x$data, function(trace) isTRUE(trace$showlegend), logical(1)))
  if (has_legend) {
    widget$x$layout$legend <- utils::modifyList(widget$x$layout$legend %||% list(),
      list(orientation = "h", x = 0, xanchor = "left", y = 1.09, yanchor = "bottom"))
    plot_margin <- widget$x$layout$margin %||% list()
    plot_margin$t <- max(64, plot_margin$t %||% 0)
    widget$x$layout$margin <- plot_margin
  }
  widget <- plotly::layout(widget, autosize = TRUE, paper_bgcolor = "transparent", plot_bgcolor = "transparent",
    font = list(family = family, color = text, size = 12),
    legend = list(font = list(family = family, color = text)), hoverlabel = list(bgcolor = if (dark) "#182131" else "#ffffff", font = list(color = text, family = family)))
  plotly::config(widget, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"),
    toImageButtonOptions = list(format = "png", filename = name))
}

bind_chart <- function(output, id, chart, empty = "No measured values are available for this view.") {
  force(chart)
  force(empty)
  session <- shiny::getDefaultReactiveDomain()
  output[[id]] <- plotly::renderPlotly({
    plot <- require_value(chart(), empty)
    dark <- if (is.function(session$userData$iq_theme)) identical(session$userData$iq_theme(), "dark") else FALSE
    iq_plotly(plot, dark, id)
  })
  output[[paste0(id, "_png")]] <- shiny::downloadHandler(filename = function() paste0(id, ".png"), content = function(file) {
    ggplot2::ggsave(file, require_value(chart(), empty), device = "png", width = 10, height = 6, dpi = 160, bg = "white")
  })
}

bind_csv <- function(output, id, data, name) {
  force(data)
  force(name)
  output[[id]] <- shiny::downloadHandler(filename = function() paste0(name, ".csv"), content = function(path) {
    write_csv(require_value(data(), "No results are available to export."), path)
  })
}

product_choices <- function(catalog) stats::setNames(catalog$stock_code, paste0(catalog$description, "  [", catalog$stock_code, "]"))
iq_product_names <- function(key, catalog) {
  codes <- split_keys(key)
  labels <- stats::setNames(catalog$description, catalog$stock_code)
  vapply(codes, function(items) paste(ifelse(is.na(labels[items]), items, labels[items]), collapse = " + "), character(1))
}

iq_facts <- function(labels, values) shiny::div(class = "iq-list", Map(function(label, value) {
  shiny::div(class = "iq-fact", shiny::span(label), shiny::strong(value))
}, labels, values))

iq_show_drawer <- function(title, ...) {
  dialog <- shiny::modalDialog(title = title, ..., easyClose = TRUE, size = "l",
    footer = shiny::modalButton("Close"), fade = TRUE)
  shiny::showModal(htmltools::tagAppendAttributes(dialog, class = "iq-detail"))
}

iq_pipeline <- function() {
  stages <- c(Selection = "Choose disjoint invoice periods", Cleaning = "Audit and reconcile invoice lines",
    Transformation = "Encode sparse product baskets", Mining = "Compare exact frequent itemsets",
    Evaluation = "Score and validate frozen rules")
  shiny::div(class = "iq-pipeline", lapply(names(stages), function(stage) {
    shiny::div(shiny::strong(stage), shiny::span(stages[[stage]]))
  }))
}
