#' Options of one fair-share calculation
#'
#' The likelihood of the IPCC budget is fixed at 50 %; `fs_translate()` gives the likelihood at which the same
#' budget holds for another warming level.
#'
#' @param rule Allocation rule. Version 1: `"equal_per_capita"`.
#' @param gas Gas basis: `"net_co2"` (fossil, industry and land-use CO2), `"gross_co2"` (without land use),
#'   `"net_ghg"`, `"gross_ghg"` (CO2 plus CH4, N2O and F-gases, AR6 GWP100). Only `"net_co2"` has an IPCC budget,
#'   so the other bases take past windows and single past years only.
#' @param warming Warming level of the IPCC budget, 1.5 to 2.0 in steps of 0.1 (degrees C above 1850-1900).
#' @param start First year of the window, 1850 or later.
#' @param end Last year of the window: `"budget"` (the past to `data_end` plus the remaining IPCC budget), or a
#'   past year (`data_end` or earlier) for an accounting of the past only.
#' @param pop_end Last year of the population weights when `end = "budget"`.
#' @param single_year If set, a single year: the share is that year's population share and the window options are
#'   ignored.
#' @param budget `"within"` (cumulative emissions never exceed the budget) or `"overshoot"` (they exceed it and
#'   return to it by 2100).
#' @param overshoot_category IPCC AR6 WGIII category whose net-negative CO2 after net zero sets the overshoot:
#'   `"C2"` (return after high overshoot) or `"C1"` (limited overshoot).
#' @param data_end Latest year of the historical data.
#' @param landuse Land-use accounting for the net bases: `"bookkeeping"` (the models behind the IPCC budgets) or
#'   `"inventory"` (national greenhouse gas inventories, from 1990; the budget is then 170 GtCO2 lower, as in IPCC
#'   AR6 WGIII Cross-Chapter Box 6).
#' @return A list of class `fs_options`.
fs_options <- function(rule = "equal_per_capita", gas = "net_co2", warming = 1.5, start = 1990, end = "budget",
                       pop_end = 2050, single_year = NULL, budget = "within", overshoot_category = "C2",
                       data_end = 2025, landuse = "bookkeeping") {
  rule <- match.arg(rule, "equal_per_capita")
  gas <- match.arg(gas, c("net_co2", "gross_co2", "net_ghg", "gross_ghg"))
  landuse <- match.arg(landuse, c("bookkeeping", "inventory"))
  if (landuse == "inventory" && gas %in% c("gross_co2", "gross_ghg")) {
    stop("landuse = \"inventory\" applies to the net bases only")
  }
  first <- if (is.null(single_year)) start else single_year
  if (landuse == "inventory" && is.numeric(first) && first < 1990) {
    stop("national inventories start in 1990; use a window or year from 1990 with landuse = \"inventory\"")
  }
  budget <- match.arg(budget, c("within", "overshoot"))
  overshoot_category <- match.arg(overshoot_category, c("C2", "C1"))
  if (length(warming) != 1 || abs(warming * 10 - round(warming * 10)) > 1e-9 || warming < 1.5 - 1e-9 ||
      warming > 2.0 + 1e-9) {
    stop("warming must be 1.5, 1.6, ..., 2.0")
  }
  warming <- round(warming, 1)
  whole <- function(x, what) {
    if (length(x) != 1 || !is.numeric(x) || is.na(x) || x != round(x)) stop(what, " must be a whole year")
    as.integer(x)
  }
  data_end <- whole(data_end, "data_end")
  if (is.null(single_year)) {
    start <- whole(start, "start")
    pop_end <- whole(pop_end, "pop_end")
    if (start < 1850 || start > data_end) stop("start must be between 1850 and ", data_end)
    if (identical(end, "budget")) {
      if (gas != "net_co2") stop("only net_co2 has an IPCC budget; give a past end year for ", gas)
      if (pop_end <= data_end || pop_end > 2100) stop("pop_end must be after ", data_end, " and at most 2100")
    } else {
      if (is.character(end)) stop("end must be \"budget\" or a year")
      end <- whole(end, "end")
      if (end < start || end > data_end) stop("end must be \"budget\" or a year from start to ", data_end)
    }
  } else {
    single_year <- whole(single_year, "single_year")
    if (single_year < 1850 || single_year > 2100) stop("single_year must be between 1850 and 2100")
  }
  structure(list(rule = rule, gas = gas, warming = warming, likelihood = 50, start = as.integer(start), end = end,
                 pop_end = as.integer(pop_end), single_year = single_year, budget = budget,
                 overshoot_category = overshoot_category, data_end = data_end, landuse = landuse),
            class = "fs_options")
}
