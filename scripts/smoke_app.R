source("global.R", encoding = "UTF-8")
assert_packages(c(MBA_PACKAGES, "fim4r", "visNetwork", "curl", "httpuv"))
port <- httpuv::randomPort()
log <- tempfile(fileext = ".log")
server <- callr::r_bg(function(path, libraries, port) {
  .libPaths(libraries)
  shiny::runApp(path, launch.browser = FALSE, host = "127.0.0.1", port = port)
}, args = list(MBA_ROOT, .libPaths(), port), supervise = TRUE, stdout = log, stderr = "2>&1")
tryCatch({
  endpoint <- paste0("http://127.0.0.1:", port)
  deadline <- Sys.time() + 60
  response <- NULL
  while (server$is_alive() && Sys.time() < deadline) {
    response <- tryCatch(curl::curl_fetch_memory(endpoint, handle = curl::new_handle(connecttimeout = 1, timeout = 2)),
                         error = function(e) NULL)
    if (!is.null(response) && response$status_code == 200L) break
    Sys.sleep(.2)
  }
  if (is.null(response) || response$status_code != 200L) {
    if (server$is_alive()) server$kill()
    stop("Shiny did not return HTTP 200. Worker output: ", paste(readLines(log, warn = FALSE), collapse = "\n"))
  }
  html <- rawToChar(response$content)
  ids <- paste0('id="nav_', c("overview", "dataset", "basket", "rules", "recommendations", "bundles", "insights",
      "mining", "comparison", "scale", "verify", "holdout", "history", "exports", "settings", "methodology"), '"')
  stopifnot(all(vapply(ids, grepl, logical(1), x = html, fixed = TRUE)))
  css <- curl::curl_fetch_memory(paste0(endpoint, "/styles.css"))
  stopifnot(css$status_code == 200L, grepl("--iq-surface", rawToChar(css$content), fixed = TRUE))
  js <- curl::curl_fetch_memory(paste0(endpoint, "/basketiq.js"))
  stopifnot(js$status_code == 200L, grepl("basketiq-theme", rawToChar(js$content), fixed = TRUE))
  cat("Shiny returned HTTP 200, all sixteen BasketIQ pages, CSS, and navigation JavaScript.\n")
}, finally = {
  if (server$is_alive()) server$kill()
  unlink(log)
})
