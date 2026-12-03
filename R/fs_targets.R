#' Yearly emission paths that spend the remaining allocation
#'
#' Arithmetic paths, one per country, whose yearly values from `data_end + 1` add up exactly to the country's
#' remaining allocation R (`remaining` of `fs_share()`). They show what the allocation implies under an assumed path
#' shape; they are not proposed or recommended national pathways, and they are not checked for feasibility.
#'
#' Let E0 be the country's emissions in `data_end`, n = `floor_from` - `data_end`, T = `floor_to` - `data_end`,
#' w(t) = (exp(-k (t - data_end)) - exp(-k n)) / (1 - exp(-k n)) for t up to `floor_from` and 0 after, with
#' k = ln(100) / n (99 % of the way in n years, then the rest), and W the sum of w(t).
#'
#' - `"decline"` (E0 > 0 and R >= W E0): emissions decline exponentially, E(t) = E0 exp(-r (t - data_end)) with
#'   r = ln(1 + E0 / R), so that the yearly emissions from `data_end + 1` on add up to R; the part after the last
#'   target year is `after_last_pct`.
#' - `"floor"` (all other countries): emissions move from E0 to a constant level L, reached in `floor_from` and held
#'   to `floor_to`: E(t) = L + (E0 - L) w(t), with L = (R - E0 W) / (T - W), so that the yearly emissions from
#'   `data_end + 1` to `floor_to` add up to R. L < 0: net removals or acquired allowances every year; L > 0
#'   (countries with E0 <= 0 and R > 0): the yearly emissions the allocation allows. At R = W E0 both shapes reach
#'   zero by `floor_from`, so the switch between them is continuous.
#'
#' @param res A result of `fs_share()` for a budget window (`end = "budget"`).
#' @param years Years to report, after `data_end` and up to `floor_to`.
#' @param floor_from Year in which a `"floor"` path reaches its constant level.
#' @param floor_to Last year of a `"floor"` path.
#' @return A data frame, one row per country and year: `iso3`, `country`, `year`, `target` (MtCO2 per year),
#'   `change_pct` (against `data_end`, countries with positive emissions in `data_end`), `rate_pct_per_year`
#'   (`"decline"`: yearly decline 100 (1 - exp(-r))), `floor` (L, MtCO2 per year), `floor_t_per_capita` (L per person
#'   in `data_end`), `status`, `deficit` (MtCO2: minus the sum of the negative yearly values to `floor_to`, the net
#'   removals or acquired allowances of the path) and `after_last_pct` (`"decline"`: share of R emitted after the
#'   last year reported).
fs_targets <- function(res, years = c(2026, seq(2030, 2100, 5)), floor_from = 2030, floor_to = 2100) {
  opts <- attr(res, "options")
  if (is.null(attr(res, "budget"))) stop("targets need a budget window (end = \"budget\")")
  t0 <- opts$data_end
  if (floor_from <= t0 || floor_to < floor_from) stop("need data_end < floor_from <= floor_to")
  if (any(years <= t0) || any(years > floor_to)) stop("years must be after ", t0, " and at most ", floor_to)
  e0 <- res$emitted_last
  r <- res$remaining
  all_years <- (t0 + 1):floor_to
  n <- floor_from - t0
  kd <- log(100) / n
  w <- ifelse(all_years <= floor_from, (exp(-kd * (all_years - t0)) - exp(-kd * n)) / (1 - exp(-kd * n)), 0)
  big_w <- sum(w)
  big_t <- length(all_years)
  status <- ifelse(is.na(e0) | is.na(r), NA_character_, ifelse(e0 > 0 & r >= big_w * e0, "decline", "floor"))
  k <- ifelse(status %in% "decline", log(1 + e0 / r), NA_real_)
  lvl <- ifelse(status %in% "floor", (r - e0 * big_w) / (big_t - big_w), NA_real_)
  rows <- lapply(seq_len(nrow(res)), function(i) {
    p <- switch(if (is.na(status[i])) "none" else status[i],
                "decline" = e0[i] * exp(-k[i] * (all_years - t0)),
                "floor" = lvl[i] + (e0[i] - lvl[i]) * w,
                rep(NA_real_, length(all_years)))
    if (identical(status[i], "floor") && abs(sum(p) - r[i]) > 1e-9 * max(1, abs(r[i]))) {
      stop("the path of ", res$iso3[i], " does not add up to its remaining allocation")
    }
    target <- p[match(years, all_years)]
    data.frame(iso3 = res$iso3[i], country = res$country[i], year = years, target = target,
               change_pct = if (!is.na(e0[i]) && e0[i] > 0) 100 * (target / e0[i] - 1) else NA_real_,
               rate_pct_per_year = if (identical(status[i], "decline")) 100 * (1 - exp(-k[i])) else NA_real_,
               floor = lvl[i], floor_t_per_capita = lvl[i] / res$population[i] * 1000, status = status[i],
               deficit = if (is.na(status[i])) NA_real_ else -sum(pmin(p, 0)),
               after_last_pct = if (identical(status[i], "decline")) 100 * exp(-k[i] * (max(years) - t0)) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
