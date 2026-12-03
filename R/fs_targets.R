#' Yearly allocations that spend the remaining allocation by 2100
#'
#' Splits each country's remaining allocation R (`remaining` of `fs_share()`, MtCO2 from `data_end + 1`) into
#' yearly amounts from `data_end + 1` to `floor_to` that add up exactly to R. They are arithmetic, not proposed or
#' recommended national pathways, and they are not checked for feasibility. With E0 the country's net CO2 in
#' `data_end`, n = `floor_to` - `data_end` and j = 1, ..., n the years after `data_end`:
#'
#' - `"negative"` (R <= 0): the same amount every year, R / n;
#' - `"decreasing"` (E0 > 0 and 0 < R < n E0): a straight line from E0 down to zero in the year R runs out, then
#'   zero; if R is more than such a line to zero in `floor_to` holds ((n - 1) / 2 years of E0), a straight line from E0
#'   down to the level x in `floor_to` that spends R, x = E0 + 2 (R - n E0) / (n + 1);
#' - `"increasing"` (R >= n E0, which includes every country with E0 <= 0 and R > 0): a straight line from E0 up to
#'   the level x in `floor_to` that spends R (same formula). These countries can sell what they do not emit.
#'
#' @param res A result of `fs_share()` for a budget window (`end = "budget"`).
#' @param years Years to report, after `data_end` and up to `floor_to`.
#' @param floor_to Last year of the allocations.
#' @return A data frame, one row per country and year: `iso3`, `country`, `year`, `target` (MtCO2 in that year),
#'   `change_pct` (against `data_end`, countries with positive emissions in `data_end`), `floor` (`"negative"`: the
#'   yearly amount R / n, MtCO2), `floor_t_per_capita` (the same per person in `data_end`), `status` and `deficit`
#'   (MtCO2: minus the sum of the negative yearly amounts).
fs_targets <- function(res, years = c(2026, seq(2030, 2100, 5)), floor_to = 2100) {
  opts <- attr(res, "options")
  if (is.null(attr(res, "budget"))) stop("targets need a budget window (end = \"budget\")")
  t0 <- opts$data_end
  if (floor_to <= t0) stop("floor_to must be after ", t0)
  if (any(years <= t0) || any(years > floor_to)) stop("years must be after ", t0, " and at most ", floor_to)
  n <- floor_to - t0
  j <- seq_len(n)
  line_to <- function(e0, r) {                 # straight line from e0 (j = 0) to the level in floor_to that spends r
    x <- e0 + 2 * (r - n * e0) / (n + 1)
    e0 + (x - e0) * j / n
  }
  to_zero <- function(e0, r) {                 # straight line from e0 to zero in the year r runs out
    rho <- r / e0
    for (m in seq_len(n)) {
      if (m <= rho) next
      tau <- m * (m + 1) / (2 * (m - rho))
      if (tau > m && tau <= m + 1) return(pmax(0, e0 * (1 - j / tau)))
    }
    stop("no straight line to zero spends the allocation")
  }
  rows <- lapply(seq_len(nrow(res)), function(i) {
    e0 <- res$emitted_last[i]
    r <- res$remaining[i]
    if (is.na(e0) || is.na(r)) {
      s <- NA_character_
      p <- rep(NA_real_, n)
    } else if (r <= 0) {
      s <- "negative"
      p <- rep(r / n, n)
    } else if (r >= n * e0) {
      s <- "increasing"
      p <- line_to(e0, r)
    } else {
      s <- "decreasing"
      p <- if (r >= (n - 1) / 2 * e0) line_to(e0, r) else to_zero(e0, r)
    }
    if (!is.na(s) && abs(sum(p) - r) > 1e-9 * max(1, abs(r))) {
      stop("the allocations of ", res$iso3[i], " do not add up to its remaining allocation")
    }
    target <- p[match(years, t0 + j)]
    lvl <- if (identical(s, "negative")) r / n else NA_real_
    data.frame(iso3 = res$iso3[i], country = res$country[i], year = years, target = target,
               change_pct = if (!is.na(e0) && e0 > 0) 100 * (target / e0 - 1) else NA_real_,
               floor = lvl, floor_t_per_capita = lvl / res$population[i] * 1000, status = s,
               deficit = if (is.na(s)) NA_real_ else -sum(pmin(p, 0)), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
