#' Fair shares for every country: equal cumulative per capita, with modifiers
#'
#' With the capability modifier every population count below is weighted by F(the country's GDP per person) (Pelz et
#' al. 2025); otherwise the weight is 1.
#'
#' Window with the IPCC budget (`end = "budget"`, net CO2 only):
#' share = the country's person-years from `start` to `pop_end` / the world's (Fanning & Hickel 2023);
#' fair = share x (global emissions from `start` to `data_end` + the remaining budget for countries);
#' remaining = fair - the country's emissions from `start` to `data_end`.
#' Past window (`end` a year): the same with the window's actual global emissions; remaining sums to zero.
#' Single year: share = that year's population share; for a past year fair = share x that year's global emissions.
#' Debt (also reported) is the year-by-year form of Neumayer (2000) and Matthews (2016):
#' sum over past years of [country emissions - global emissions x population share in that year].
#' "Global" means the sum over the countries covered; international bunkers are outside it.
#' `years_left` (remaining / emissions in `data_end`) is given for budget windows only; `emitted_last` is the
#' country's emissions in `data_end` (NA when the window ends before it); `population` is its population in
#' `data_end`, thousand persons.
#'
#' @param opts An `fs_options` object.
#' @param data The list from `fs_data()`.
#' @return A data frame, one row per country: `iso3`, `country`, `share`, `fair`, `emitted`, `remaining`,
#'   `remaining_t_per_capita`, `years_left`, `emitted_last`, `debt`, for `budget = "overshoot"` also `fair_peak` and
#'   `removal`, and with the capability modifier also `gdp_per_capita` (the average used) and `capability_weight`.
#'   Emissions in MtCO2 (MtCO2e for the GHG bases). Attributes: `options`, `budget`, `world_total`, `coverage`.
fs_share <- function(opts, data) {
  stopifnot(inherits(opts, "fs_options"))
  bunkers <- c("WLD", "XIA", "XIS")
  # territories whose emissions the source counts in another country: population and every emission part
  # go to that country
  p0 <- data$population
  into <- stats::setNames(p0$iso3_emissions, p0$iso3)
  into <- into[!duplicated(names(into))]
  part <- function(x, col) {
    x <- x[!x$iso3 %in% bunkers, c("iso3", "year", col)]
    names(x) <- c("iso3", "year", "value")
    x$iso3 <- ifelse(x$iso3 %in% names(into), into[x$iso3], x$iso3)
    x <- x[!is.na(x$value), ]
    if (!nrow(x)) return(x)
    stats::aggregate(value ~ iso3 + year, data = x, FUN = sum)
  }
  fossil <- part(data$co2_fossil, "mtco2")
  parts <- list(fossil = fossil)
  if (opts$gas %in% c("net_co2", "net_ghg")) {
    lu <- if (identical(opts$landuse, "inventory")) data$co2_landuse_inventory else data$co2_landuse
    parts$landuse <- part(lu, "mtco2")
  }
  if (opts$gas %in% c("gross_ghg", "net_ghg")) parts$other <- part(data$other_gases, "mtco2e")

  names_tab <- unique(p0[p0$iso3 == p0$iso3_emissions, c("iso3", "country")])
  pop <- stats::aggregate(pop_thousand ~ iso3_emissions + year, data = p0, FUN = sum)
  names(pop)[1] <- "iso3"
  iso <- sort(intersect(unique(pop$iso3), unique(fossil$iso3)))
  coverage <- list(
    countries = length(iso),
    no_population = setdiff(unique(fossil$iso3), iso),
    no_emissions = setdiff(unique(pop$iso3), iso)
  )

  past_end <- if (!is.null(opts$single_year)) min(opts$single_year, opts$data_end)
              else if (identical(opts$end, "budget")) opts$data_end else opts$end
  past_start <- if (!is.null(opts$single_year)) opts$single_year else opts$start
  past_years <- if (past_start <= past_end) past_start:past_end else integer(0)
  if (length(past_years)) {
    for (nm in names(parts)) {
      if (max(parts[[nm]]$year) < max(past_years)) {
        stop("the ", nm, " data end in ", max(parts[[nm]]$year), ", before ", max(past_years),
             "; set data_end to the last year of the data")
      }
    }
  }

  # emissions by country and past year; a missing part counts as zero
  e <- expand.grid(iso3 = iso, year = past_years, stringsAsFactors = FALSE)
  e$value <- numeric(nrow(e))
  key <- paste(e$iso3, e$year)
  for (p in parts) {
    v <- p$value[match(key, paste(p$iso3, p$year))]
    e$value <- e$value + ifelse(is.na(v), 0, v)
  }

  popw <- function(years) {
    x <- pop[pop$iso3 %in% iso & pop$year %in% years, ]
    if (length(setdiff(years, unique(x$year)))) stop("population missing for some of the years ", min(years), "-", max(years))
    x
  }

  # population weights: 1 for equal per capita; for capability F(GDP per person), the GDP per person being total GDP
  # over total population in gdp_years (Pelz et al. 2025); countries without GDP data get the world average
  x <- stats::setNames(rep(1, length(iso)), iso)
  ybar <- stats::setNames(rep(NA_real_, length(iso)), iso)
  if ("capability" %in% opts$modifiers) {
    col <- if (opts$gdp_basis == "mer") "gdppc_mer" else "gdppc_ppp"
    gy <- opts$gdp_years[1]:opts$gdp_years[2]
    g <- data$gdp[data$gdp$iso3 %in% iso & data$gdp$year %in% gy & !is.na(data$gdp[[col]]), c("iso3", "year", col)]
    m <- merge(g, popw(gy), by = c("iso3", "year"))
    yb <- tapply(m[[col]] * m$pop_thousand, m$iso3, sum) / tapply(m$pop_thousand, m$iso3, sum)
    ybar[] <- sum(m[[col]] * m$pop_thousand) / sum(m$pop_thousand)
    ybar[names(yb)] <- yb
    f <- switch(opts$capability_fn, inv_sqrt = function(v) 1 / sqrt(v), inv = function(v) 1 / v,
                inv_asinh = function(v) 1 / asinh(v))
    x[] <- f(ybar)
    coverage$no_gdp <- setdiff(iso, names(yb))
  }

  # year-by-year debt over the past years of the window
  debt <- stats::setNames(rep(NA_real_, length(iso)), iso)
  if (length(past_years)) {
    px <- popw(past_years)
    px$w <- px$pop_thousand * x[px$iso3]
    px$pshare <- px$w / stats::ave(px$w, px$year, FUN = sum)
    ex <- merge(e, px[, c("iso3", "year", "pshare")], all.x = TRUE)
    ex$global <- stats::ave(ex$value, ex$year, FUN = sum)
    d <- tapply(ex$value - ex$global * ex$pshare, ex$iso3, sum)
    debt[names(d)] <- d
  }

  emitted <- tapply(e$value, e$iso3, sum)[iso]
  budget <- NULL
  if (!is.null(opts$single_year)) {
    px <- popw(opts$single_year)
    w <- px$pop_thousand * x[px$iso3]
    share <- as.numeric((w / sum(w))[match(iso, px$iso3)])
    if (opts$single_year <= opts$data_end) {
      world <- sum(emitted)
      fair <- share * world
      remaining <- fair - emitted
    } else {
      world <- NA_real_
      fair <- remaining <- emitted <- rep(NA_real_, length(iso))
    }
  } else {
    py <- if (identical(opts$end, "budget")) opts$start:opts$pop_end else opts$start:opts$end
    px <- popw(py)
    pys <- tapply(px$pop_thousand, px$iso3, sum)[iso] * x[iso]
    share <- as.numeric(pys / sum(pys))
    world <- sum(emitted)
    if (identical(opts$end, "budget")) {
      budget <- fs_budget(opts, data)
      world <- world + 1000 * budget$remaining_countries
    }
    fair <- share * world
    remaining <- fair - emitted
  }

  pop_last <- pop[pop$iso3 %in% iso & pop$year == opts$data_end, ]
  pop_last <- pop_last$pop_thousand[match(iso, pop_last$iso3)]
  e_last <- e[e$year == opts$data_end, ]
  e_last <- if (nrow(e_last)) e_last$value[match(iso, e_last$iso3)] else rep(NA_real_, length(iso))

  out <- data.frame(
    iso3 = iso,
    country = names_tab$country[match(iso, names_tab$iso3)],
    share = share,
    fair = as.numeric(fair),
    emitted = as.numeric(emitted),
    remaining = as.numeric(remaining),
    remaining_t_per_capita = as.numeric(remaining) / pop_last * 1000,
    years_left = if (!is.null(budget)) ifelse(!is.na(e_last) & e_last > 0, as.numeric(remaining) / e_last, NA_real_)
                 else NA_real_,
    emitted_last = as.numeric(e_last),
    population = as.numeric(pop_last),
    debt = as.numeric(debt[iso]),
    stringsAsFactors = FALSE
  )
  if (!is.null(budget) && opts$budget == "overshoot") {
    out$removal <- out$share * 1000 * budget$overshoot_countries
    out$fair_peak <- out$fair + out$removal
  }
  if ("capability" %in% opts$modifiers) {
    out$gdp_per_capita <- as.numeric(ybar[iso])
    out$capability_weight <- as.numeric(x[iso])
  }
  attr(out, "options") <- opts
  attr(out, "budget") <- budget
  attr(out, "world_total") <- world
  attr(out, "coverage") <- coverage
  out
}
