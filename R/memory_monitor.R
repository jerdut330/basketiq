memory_reading <- function() {
  info <- tryCatch(ps::ps_memory_info(), error = function(e) numeric())
  hwm <- if ("peak_wset" %in% names(info)) unname(info[["peak_wset"]]) else {
    value <- tryCatch(ps::ps_memory_full_info()["maxrss"], error = function(e) NA_real_)
    unname(value)
  }
  c(rss = unname(info["rss"])[1L], hwm = hwm[1L])
}

begin_memory <- function() {
  reset <- FALSE
  if (identical(Sys.info()[["sysname"]], "Linux") && file.exists("/proc/self/clear_refs")) {
    reset <- tryCatch({
      suppressWarnings(cat("5\n", file = "/proc/self/clear_refs"))
      TRUE
    }, error = function(e) FALSE)
  }
  c(memory_reading(), reset = as.numeric(reset))
}

mining_memory <- function(baseline, final) {
  all_values <- c(baseline[c("rss", "hwm")], final[c("rss", "hwm")])
  known <- all(is.finite(all_values)) && (isTRUE(baseline[["reset"]] == 1) ||
    final[["hwm"]] > baseline[["hwm"]] || baseline[["rss"]] == baseline[["hwm"]])
  list(baseline_mib = unname(baseline["rss"]) / 2^20,
       peak_mib = if (known) unname(final["hwm"]) / 2^20 else NA_real_,
       lifetime_peak_mib = unname(final["hwm"]) / 2^20,
       method = if (known && isTRUE(baseline[["reset"]] == 1)) "Reset OS high-water mark" else
         if (known) "OS process high-water mark established in interval" else "Mining high-water mark unavailable")
}
