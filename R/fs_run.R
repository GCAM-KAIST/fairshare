#' Run several option sets and stack the results
#'
#' @param options A list of `fs_options` objects. By default, net CO2 with a remaining budget for every warming
#'   level (staying within it): from 1990 with the IGCC 2025 budget and with the IPCC AR6 budget, each with
#'   national-inventory and with bookkeeping land use; from 1850 with bookkeeping land use (IGCC 2025); the IPCC
#'   AR6 WGIII C2 overshoot at 1.5 C on both land-use bases; and the past windows 1990 to `data_end` for all four
#'   gas bases (net bases on both land-use bases) and 1850 to `data_end` (bookkeeping).
#' @param data The list from `fs_data()`.
#' @return One long data frame: the columns of `fs_share()` plus the options of each run.
fs_run <- function(options = NULL, data = fs_data()) {
  if (is.null(options)) {
    warmings <- seq(1.5, 2.0, 0.1)
    gases <- c("net_co2", "gross_co2", "net_ghg", "gross_ghg")
    grid <- expand.grid(warming = warmings, budget_source = c("igcc2025", "ar6"),
                        landuse = c("inventory", "bookkeeping"), stringsAsFactors = FALSE)
    options <- c(
      lapply(seq_len(nrow(grid)), function(i) {
        fs_options(warming = grid$warming[i], budget_source = grid$budget_source[i], landuse = grid$landuse[i])
      }),
      lapply(warmings, function(w) fs_options(warming = w, start = 1850, landuse = "bookkeeping")),
      lapply(c("inventory", "bookkeeping"), function(l) fs_options(budget = "overshoot", budget_source = "ar6",
                                                                   landuse = l)),
      lapply(gases, function(g) fs_options(gas = g, end = 2025)),
      lapply(c("net_co2", "net_ghg"), function(g) fs_options(gas = g, end = 2025, landuse = "bookkeeping")),
      lapply(gases, function(g) fs_options(gas = g, start = 1850, end = 2025, landuse = "bookkeeping"))
    )
  }
  res <- lapply(options, function(o) {
    r <- fs_share(o, data)
    fs_check(r)
    budget_window <- identical(o$end, "budget") && is.null(o$single_year)
    if (is.null(r$removal)) r$removal <- NA_real_
    if (is.null(r$fair_peak)) r$fair_peak <- NA_real_
    if (is.null(r$gdp_per_capita)) r$gdp_per_capita <- NA_real_
    if (is.null(r$capability_weight)) r$capability_weight <- NA_real_
    net <- o$gas %in% c("net_co2", "net_ghg")
    r$rule <- o$rule
    r$modifiers <- if (length(o$modifiers)) paste(sort(o$modifiers), collapse = "+") else "none"
    r$capability_fn <- if ("capability" %in% o$modifiers) o$capability_fn else NA_character_
    r$gdp_basis <- if ("capability" %in% o$modifiers) o$gdp_basis else NA_character_
    r$gas <- o$gas
    r$landuse <- if (net) o$landuse else NA_character_
    r$budget_source <- if (budget_window) o$budget_source else NA_character_
    r$landuse_gap_end <- if (budget_window && net && o$landuse == "inventory") o$landuse_gap_end else NA_integer_
    r$warming <- if (budget_window) o$warming else NA_real_
    r$likelihood_pct <- if (budget_window) 50 else NA_real_
    r$start <- if (is.null(o$single_year)) o$start else o$single_year
    r$end <- if (!is.null(o$single_year)) as.character(o$single_year) else as.character(o$end)
    r$pop_end <- if (budget_window) o$pop_end else NA_integer_
    r$budget <- if (budget_window) o$budget else NA_character_
    r$overshoot_category <- if (identical(r$budget[1], "overshoot")) o$overshoot_category else NA_character_
    r
  })
  do.call(rbind, res)
}
