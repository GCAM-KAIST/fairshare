#' Global quantities of the remaining carbon budget
#'
#' The remaining budget at 50 % likelihood after `data_end`, first on the bookkeeping land-use basis of the budget
#' estimates:
#' - `budget_source = "igcc2025"`: Indicators of Global Climate Change 2025 (Forster et al. 2026), Table 8, from
#'   1 January 2026;
#' - `budget_source = "ar6"`: IPCC AR6 WGI Table 5.8 from 1 January 2020, less the global net CO2 of 2020 to
#'   `data_end` (fossil and industry CO2 including international bunkers, plus bookkeeping land-use CO2);
#' - `budget = "overshoot"` (AR6, 1.5 C): the IPCC AR6 WGIII category C2 medians from 2020, to net zero CO2 (the peak)
#'   and to 2100 (the end), less the same 2020 to `data_end` emissions; `remaining` is the end amount and
#'   `overshoot` the net-negative CO2 between the two.
#'
#' With `landuse = "inventory"` the budget is then lowered by the gap between bookkeeping and inventory land-use CO2:
#' the global gap in `data_end` is kept for the first year after `data_end` and falls linearly to zero in
#' `landuse_gap_end`; `inventory_adjustment` is the sum of these yearly gaps.
#'
#' International aviation and shipping keep their share of global fossil CO2 in `data_end` of the budget on the
#' bookkeeping basis; the rest, less the land-use adjustment (which concerns countries' land only), is for countries.
#'
#' @param opts An `fs_options` object.
#' @param data The list from `fs_data()`.
#' @return A list, all in GtCO2: `budget_2020` (AR6 budget from 2020, NA for IGCC 2025), `emitted_2020_to_end`
#'   (global net CO2 2020 to `data_end`, bookkeeping land use), `inventory_adjustment` (0 on the bookkeeping basis),
#'   `remaining` (after `data_end`, on the chosen land-use basis), `bunker_share`, `remaining_countries`, `overshoot`
#'   (0 unless `budget = "overshoot"`) and `overshoot_countries`.
fs_budget <- function(opts, data) {
  inventory <- identical(opts$landuse, "inventory")
  last <- opts$data_end
  yrs <- 2020:last
  world_rows <- function(x) {
    x <- x[x$iso3 == "WLD" & x$year %in% yrs, ]
    if (nrow(x) != length(yrs)) stop("global CO2 missing for some of ", min(yrs), "-", last)
    x[order(x$year), ]
  }
  fossil_world <- world_rows(data$co2_fossil)
  bk_world <- world_rows(data$co2_landuse)
  emitted <- (sum(fossil_world$mtco2) + sum(bk_world$mtco2)) / 1000
  at50 <- function(tab) {
    v <- tab$budget_gtco2[abs(tab$warming_c - opts$warming) < 1e-9 & tab$likelihood_pct == 50]
    if (length(v) != 1) stop("no budget row for ", opts$warming, " C at 50 %")
    v
  }
  b2020 <- NA_real_
  o <- 0
  if (opts$budget == "overshoot") {
    c2 <- data$wg3[data$wg3$category == opts$overshoot_category, ]
    remaining_bk <- c2$to_2100_gtco2 - emitted
    o <- c2$to_net_zero_gtco2 - c2$to_2100_gtco2
  } else if (opts$budget_source == "ar6") {
    b2020 <- at50(data$rcb)
    remaining_bk <- b2020 - emitted
  } else {
    remaining_bk <- at50(data$igcc)
  }
  adjustment <- 0
  if (inventory) {
    inv_world <- world_rows(data$co2_landuse_inventory)
    gap0 <- (bk_world$mtco2[bk_world$year == last] - inv_world$mtco2[inv_world$year == last]) / 1000
    fut <- (last + 1):opts$landuse_gap_end
    gap <- ifelse(fut == last + 1, gap0, gap0 * (opts$landuse_gap_end - fut) / (opts$landuse_gap_end - last - 1))
    adjustment <- sum(gap)
  }
  bunkers_last <- sum(data$co2_fossil$mtco2[data$co2_fossil$iso3 %in% c("XIA", "XIS") & data$co2_fossil$year == last])
  share <- bunkers_last / fossil_world$mtco2[fossil_world$year == last]
  remaining <- remaining_bk - adjustment
  list(budget_2020 = b2020, emitted_2020_to_end = emitted, inventory_adjustment = adjustment, remaining = remaining,
       bunker_share = share, remaining_countries = remaining_bk * (1 - share) - adjustment, overshoot = o,
       overshoot_countries = o * (1 - share))
}
