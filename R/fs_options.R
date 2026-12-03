#' Options of one fair-share calculation
#'
#' The likelihood of the remaining carbon budget is fixed at 50 %; `fs_translate()` gives the likelihood at which
#' the same budget holds for another warming level.
#'
#' @param rule The allocation rule: `"equal_per_capita"`, equal cumulative per capita (shares of person-years in the
#'   window). It is the only rule; modifiers adjust it.
#' @param modifiers Modifiers of the rule, none by default. `"capability"` (Pelz et al. 2025, Environ. Res. Lett. 20,
#'   024012, supplement eq. 2): each country's person-years are weighted by F(its GDP per person), so its share falls
#'   as GDP per person rises. Windows and years from 1990 only.
#' @param gas Gas basis: `"net_co2"` (fossil, industry and land-use CO2), `"gross_co2"` (without land use),
#'   `"net_ghg"`, `"gross_ghg"` (CO2 plus CH4, N2O and F-gases, AR6 GWP100). Only `"net_co2"` has a remaining
#'   carbon budget, so the other bases take past windows and single past years only.
#' @param warming Warming level of the budget, 1.5 to 2.0 in steps of 0.1 (degrees C of human-induced warming above
#'   1850-1900).
#' @param start First year of the window, 1850 or later.
#' @param end Last year of the window: `"budget"` (the past to `data_end` plus the remaining budget), or a past year
#'   (`data_end` or earlier) for an accounting of the past only.
#' @param pop_end Last year of the population weights when `end = "budget"`.
#' @param single_year If set, a single year: the share is that year's population share and the window options are
#'   ignored.
#' @param budget `"within"` (cumulative net CO2 never exceeds the budget) or `"overshoot"` (the cumulative amounts
#'   of IPCC AR6 WGIII category C2, with `budget_source = "ar6"` at 1.5 C only: the median amount from 2020 to net
#'   zero CO2 as the peak, then net-negative CO2 down to the median amount from 2020 to 2100).
#' @param overshoot_category IPCC AR6 WGIII category of the overshoot amounts: `"C2"` (limit warming to 1.5 C, more
#'   than 50 %, after a high overshoot).
#' @param budget_source Remaining carbon budget at 50 % likelihood: `"igcc2025"` (Indicators of Global Climate
#'   Change 2025, Forster et al. 2026, Table 8, from 1 January 2026; an annual update by AR6 authors with the AR6
#'   methods, not an IPCC assessment) or `"ar6"` (IPCC AR6 WGI Table 5.8, from 1 January 2020, less the global net CO2
#'   of 2020 to `data_end`).
#' @param data_end Latest year of the historical data.
#' @param landuse Land-use accounting for the net bases: `"inventory"` (national greenhouse gas inventories, from
#'   1990; the budget is lowered by the gap between the two land-use bases, see `landuse_gap_end`) or
#'   `"bookkeeping"` (the models behind the budgets; needed for net-basis windows or years before 1990). Ignored for
#'   the gross bases.
#' @param landuse_gap_end For `landuse = "inventory"` with a budget: the year in which the gap between bookkeeping
#'   and inventory land-use CO2 reaches zero. The gap keeps its `data_end` level in the first year after `data_end`
#'   and falls linearly to zero from the year after that. `"auto"`: 2060 at 1.5 C to 2080 at 2.0 C, linear in the
#'   warming level (Gidden et al. 2023: the gap closes in the 2050s-2060s in 1.5 C pathways and in the
#'   2070s-2080s in 2 C pathways).
#' @param capability_fn For the capability modifier, the weight F of GDP per person y: `"inv_sqrt"` (1/sqrt(y), the
#'   published choice), `"inv"` (1/y) or `"inv_asinh"` (1/asinh(y)); y in constant US$ (or international $) per
#'   person, not thousands.
#' @param gdp_basis For the capability modifier: `"mer"` (market exchange rates, constant 2015 US$, the published
#'   choice) or `"ppp"` (purchasing-power parity, constant 2021 international $).
#' @param gdp_years For the capability modifier: first and last year of the GDP per person average (published:
#'   1990-2019); the average is total GDP over total population.
#' @return A list of class `fs_options`.
fs_options <- function(rule = "equal_per_capita", gas = "net_co2", warming = 1.5, start = 1990, end = "budget",
                       pop_end = 2050, single_year = NULL, budget = "within", overshoot_category = "C2",
                       budget_source = "igcc2025", data_end = 2025, landuse = "inventory", landuse_gap_end = "auto",
                       modifiers = character(0), capability_fn = "inv_sqrt", gdp_basis = "mer",
                       gdp_years = c(1990, 2019)) {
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
  if ("capability" %in% modifiers && is.numeric(first) && first < 1990) {
    stop("the capability modifier uses GDP per person from 1990: the window or year must start in 1990 or later")
  }
  budget <- match.arg(budget, c("within", "overshoot"))
  overshoot_category <- match.arg(overshoot_category, "C2")
  budget_source <- match.arg(budget_source, c("igcc2025", "ar6"))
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
  if (budget == "overshoot" && (budget_source != "ar6" || abs(warming - 1.5) > 1e-9)) {
    stop("the overshoot amounts are those of IPCC AR6 WGIII category C2: use budget_source = \"ar6\" and warming = 1.5")
  }
  if (budget_source == "igcc2025" && data_end != 2025 && identical(end, "budget") && is.null(single_year)) {
    stop("the IGCC 2025 budgets start on 1 January 2026: data_end must be 2025")
  }
  if (identical(landuse_gap_end, "auto")) {
    landuse_gap_end <- as.integer(round(2060 + 40 * (warming - 1.5)))
  } else {
    landuse_gap_end <- whole(landuse_gap_end, "landuse_gap_end")
    if (landuse_gap_end < data_end + 2 || landuse_gap_end > 2100) {
      stop("landuse_gap_end must be \"auto\" or a year from ", data_end + 2, " to 2100")
    }
  }
  if (is.null(single_year)) {
    start <- whole(start, "start")
    pop_end <- whole(pop_end, "pop_end")
    if (start < 1850 || start > data_end) stop("start must be between 1850 and ", data_end)
    if (identical(end, "budget")) {
      if (gas != "net_co2") stop("only net_co2 has a remaining carbon budget; give a past end year for ", gas)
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
                 overshoot_category = overshoot_category, budget_source = budget_source, data_end = data_end,
                 landuse = landuse, landuse_gap_end = landuse_gap_end, modifiers = modifiers,
                 capability_fn = capability_fn, gdp_basis = gdp_basis, gdp_years = as.integer(gdp_years)),
            class = "fs_options")
}
