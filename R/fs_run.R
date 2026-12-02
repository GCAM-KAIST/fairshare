#' Run several option sets and stack the results
#'
#' @param options A list of `fs_options` objects. By default: net CO2 with the IPCC budget for every warming level,
#'   staying within the budget and with overshoot, from 1990, and staying within it from 1850; and the past windows
#'   1990 and 1850 to `data_end` for all four gas bases.
#' @param data The list from `fs_data()`.
#' @return One long data frame: the columns of `fs_share()` plus the options of each run.
fs_run <- function(options = NULL, data = fs_data()) {
  if (is.null(options)) {
    options <- c(
      unlist(lapply(seq(1.5, 2.0, 0.1), function(w) {
        lapply(c("within", "overshoot"), function(b) fs_options(warming = w, budget = b))
      }), recursive = FALSE),
      lapply(seq(1.5, 2.0, 0.1), function(w) fs_options(warming = w, start = 1850)),
      unlist(lapply(c(1990, 1850), function(s) {
        lapply(c("net_co2", "gross_co2", "net_ghg", "gross_ghg"), function(g) fs_options(gas = g, start = s, end = 2025))
      }), recursive = FALSE)
    )
  }
  res <- lapply(options, function(o) {
    r <- fs_share(o, data)
    fs_check(r)
    if (is.null(r$removal)) r$removal <- NA_real_
    if (is.null(r$fair_peak)) r$fair_peak <- NA_real_
    r$rule <- o$rule
    r$gas <- o$gas
    r$warming <- if (identical(o$end, "budget") && is.null(o$single_year)) o$warming else NA_real_
    r$likelihood_pct <- if (identical(o$end, "budget") && is.null(o$single_year)) 50 else NA_real_
    r$start <- if (is.null(o$single_year)) o$start else o$single_year
    r$end <- if (!is.null(o$single_year)) as.character(o$single_year) else as.character(o$end)
    r$pop_end <- if (identical(o$end, "budget") && is.null(o$single_year)) o$pop_end else NA_integer_
    r$budget <- if (identical(o$end, "budget") && is.null(o$single_year)) o$budget else NA_character_
    r$overshoot_category <- if (identical(r$budget[1], "overshoot")) o$overshoot_category else NA_character_
    r
  })
  do.call(rbind, res)
}
