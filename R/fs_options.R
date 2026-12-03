#' Options of one fair-share calculation
#'
#' The likelihood of the IPCC budget is fixed at 50 %; `fs_translate()` gives the likelihood at which the same
#' budget holds for another warming level.
#'
#' @param rule The allocation rule: `"equal_per_capita"`, equal cumulative per capita (shares of person-years in the
#'   window). It is the only rule; modifiers adjust it.
#' @param modifiers Modifiers of the rule, none by default. `"capability"` (Pelz et al. 2025, Environ. Res. Lett. 20,
#'   024012, supplement eq. 2): each country's person-years are weighted by F(its GDP per person), so its share falls
#'   as GDP per person rises.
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
#' @param landuse Land-use accounting for the net bases: `"inventory"` (national greenhouse gas inventories, from
#'   1990; the budget is then 170 GtCO2 lower, as in IPCC AR6 WGIII Cross-Chapter Box 6) or `"bookkeeping"` (the
#'   models behind the IPCC budgets; needed for net-basis windows or years before 1990). Ignored for the gross bases.
#' @param capability_fn For the capability modifier, the weight F of GDP per person y: `"inv_sqrt"` (1/sqrt(y), the
#'   published choice), `"inv"` (1/y) or `"inv_asinh"` (1/asinh(y), y in US$).
#' @param gdp_basis For the capability modifier: `"mer"` (market exchange rates, constant 2015 US$, the published
#'   choice) or `"ppp"` (purchasing-power parity, constant 2021 international $).
#' @param gdp_years For the capability modifier: first and last year of the GDP per person average (published:
#'   1990-2019); the average is total GDP over total population.
#' @return A list of class `fs_options`.
fs_options <- function(rule = "equal_per_capita", gas = "net_co2", warming = 1.5, start = 1990, end = "budget",
                       pop_end = 2050, single_year = NULL, budget = "within", overshoot_category = "C2",
                       data_end = 2025, landuse = "inventory", modifiers = character(0), capability_fn = "inv_sqrt",
                       gdp_basis = "mer", gdp_years = c(1990, 2019)) {
  rule <- match.arg(rule, "equal_per_capita")
  modifiers <- unique(as.character(modifiers))
  if (length(setdiff(modifiers, "capability"))) {
    stop("unknown modifier: ", paste(setdiff(modifiers, "capability"), collapse = ", "), "; available: capability")
  }
  capability_fn <- match.arg(capability_fn, c("inv_sqrt", "inv", "inv_asinh"))
  gdp_basis <- match.arg(gdp_basis, c("mer", "ppp"))
  if (length(gdp_years) != 2 || any(is.na(gdp_years)) || gdp_years[1] > gdp_years[2] || gdp_years[1] < 1990 ||
      gdp_years[2] > data_end) {
    stop("gdp_years must be two years from 1990 to ", data_end)
  }
  gas <- match.arg(gas, c("net_co2", "gross_co2", "net_ghg", "gross_ghg"))
  landuse <- match.arg(landuse, c("inventory", "bookkeeping"))
  first <- if (is.null(single_year)) start else single_year
  if (landuse == "inventory" && gas %in% c("net_co2", "net_ghg") && is.numeric(first) && first < 1990) {
    stop("national inventories start in 1990; for a net-basis window or year before 1990 use landuse = \"bookkeeping\"")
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
                 overshoot_category = overshoot_category, data_end = data_end, landuse = landuse,
                 modifiers = modifiers, capability_fn = capability_fn, gdp_basis = gdp_basis,
                 gdp_years = as.integer(gdp_years)),
            class = "fs_options")
}
