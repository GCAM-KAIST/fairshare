#' Five-yearly target emissions under exponential decline
#'
#' Each country's emissions decline exponentially from their level in `data_end`:
#' E(t) = E0 x exp(-k (t - data_end)). The rate k makes the emissions after `data_end` add up to the country's
#' remaining fair share R: the integral of E from `data_end` on is E0 / k = R, so k = E0 / R. Emissions approach
#' zero but never reach it; the share of R still to be emitted after the last target year is reported.
#'
#' A country with no remaining fair share (R <= 0) has targets of zero; -R is the amount it would have to buy or
#' remove. A country whose emissions in `data_end` are zero or negative has no decline rate; its targets are NA.
#'
#' @param res A result of `fs_share()` for a budget window (`end = "budget"`).
#' @param years Target years.
#' @return A data frame, one row per country and target year: `iso3`, `country`, `year`, `target` (emissions in that
#'   year, MtCO2 per year), `change_pct` (against `data_end`), `rate_pct_per_year` (100 k), `status` (`"decline"`,
#'   `"used up"`, `"no positive emissions"`), `to_buy` (-R where R <= 0, MtCO2) and `after_last_pct` (share of R
#'   still to be emitted after the last target year).
fs_targets <- function(res, years = seq(2030, 2100, 5)) {
  opts <- attr(res, "options")
  if (is.null(attr(res, "budget"))) stop("targets need a budget window (end = \"budget\")")
  t0 <- opts$data_end
  e0 <- res$emitted_last
  r <- res$remaining
  status <- ifelse(r <= 0, "used up", ifelse(is.na(e0) | e0 <= 0, "no positive emissions", "decline"))
  k <- ifelse(status == "decline", e0 / r, NA_real_)
  rows <- lapply(seq_len(nrow(res)), function(i) {
    target <- switch(status[i],
                     "decline" = e0[i] * exp(-k[i] * (years - t0)),
                     "used up" = rep(0, length(years)),
                     rep(NA_real_, length(years)))
    data.frame(iso3 = res$iso3[i], country = res$country[i], year = years, target = target,
               change_pct = if (!is.na(e0[i]) && e0[i] > 0) 100 * (target / e0[i] - 1) else NA_real_,
               rate_pct_per_year = 100 * k[i], status = status[i],
               to_buy = if (status[i] == "used up") -r[i] else 0,
               after_last_pct = if (status[i] == "decline") 100 * exp(-k[i] * (max(years) - t0)) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
