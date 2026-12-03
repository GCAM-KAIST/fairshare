#' Five-yearly target emissions
#'
#' Remaining fair share R > 0 ("decline"): emissions decline exponentially from their level E0 in `data_end`,
#' E(t) = E0 x exp(-k (t - data_end)), with k = E0 / R, so that the emissions after `data_end` add up to R.
#' Emissions approach zero but never reach it; the share of R still to be emitted after the last target year is
#' reported.
#'
#' R <= 0 ("debt"): an exponential decline cannot reach a negative total, so emissions move from E0 towards a
#' constant level L (the floor), E(t) = L + (E0 - L) x exp(-k (t - data_end)), with k such that a share `closure` of
#' the gap is closed by `floor_from` (99 % by 2030 by default). L is the level at which the emissions from
#' `data_end` to `floor_to` add up to R: the debt, including what is still emitted on the way down, is paid in equal
#' yearly amounts. L is negative: net removals or bought allowances every year.
#'
#' A country with R > 0 whose emissions in `data_end` are zero or negative has no target (NA).
#'
#' @param res A result of `fs_share()` for a budget window (`end = "budget"`).
#' @param years Target years.
#' @param floor_from Year by which a debt country reaches its floor.
#' @param floor_to Last year of the debt payment.
#' @param closure Share of the gap between E0 and the floor closed by `floor_from`.
#' @return A data frame, one row per country and target year: `iso3`, `country`, `year`, `target` (emissions in that
#'   year, MtCO2 per year), `change_pct` (against `data_end`), `rate_pct_per_year` (100 k), `floor` (L, MtCO2 per
#'   year, debt countries), `floor_t_per_capita` (L per person in `data_end`), `status` (`"decline"`, `"debt"`,
#'   `"no positive emissions"`), `to_buy` (-R where R <= 0, MtCO2) and `after_last_pct` (share of R still to be
#'   emitted after the last target year, decline countries).
fs_targets <- function(res, years = seq(2030, 2100, 5), floor_from = 2030, floor_to = 2100, closure = 0.99) {
  opts <- attr(res, "options")
  if (is.null(attr(res, "budget"))) stop("targets need a budget window (end = \"budget\")")
  t0 <- opts$data_end
  e0 <- res$emitted_last
  r <- res$remaining
  pop_last <- res$population
  status <- ifelse(r <= 0, "debt", ifelse(is.na(e0) | e0 <= 0, "no positive emissions", "decline"))
  # debt countries: the gap to the floor closes at rate kd; L solves L T + (E0 - L) q = R
  kd <- -log(1 - closure) / (floor_from - t0)
  horizon <- floor_to - t0
  q <- (1 - exp(-kd * horizon)) / kd
  floor_level <- ifelse(status == "debt", (r - e0 * q) / (horizon - q), NA_real_)
  k <- ifelse(status == "decline", e0 / r, ifelse(status == "debt", kd, NA_real_))
  rows <- lapply(seq_len(nrow(res)), function(i) {
    target <- switch(status[i],
                     "decline" = e0[i] * exp(-k[i] * (years - t0)),
                     "debt" = floor_level[i] + (e0[i] - floor_level[i]) * exp(-kd * (years - t0)),
                     rep(NA_real_, length(years)))
    data.frame(iso3 = res$iso3[i], country = res$country[i], year = years, target = target,
               change_pct = if (!is.na(e0[i]) && e0[i] > 0) 100 * (target / e0[i] - 1) else NA_real_,
               rate_pct_per_year = 100 * k[i], floor = floor_level[i],
               floor_t_per_capita = floor_level[i] / pop_last[i] * 1000, status = status[i],
               to_buy = if (status[i] == "debt") -r[i] else 0,
               after_last_pct = if (status[i] == "decline") 100 * exp(-k[i] * (max(years) - t0)) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
