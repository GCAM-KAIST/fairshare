#' Global quantities of the IPCC budget
#'
#' The IPCC AR6 budget counts net anthropogenic CO2 from 1 January 2020. The global net CO2 actually emitted from
#' 2020 to `data_end` (fossil including international bunkers, plus land use) is taken off. International aviation
#' and shipping keep their share of the latest year's global net CO2; the rest is for countries.
#'
#' With `landuse = "inventory"` the budget from 2020 is 170 GtCO2 lower: IPCC AR6 WGIII Chapter 7, Cross-Chapter
#' Box 6 gives the remaining budget comparable with national inventories as 170 GtCO2-eq lower than the models'
#' budget for pathways in line with 1.5 C and well below 2 C. Land use in 2020 to `data_end` is then counted on the
#' inventory basis too.
#'
#' @param opts An `fs_options` object.
#' @param data The list from `fs_data()`.
#' @return A list: `budget_2020` (GtCO2 from 2020, 50 %, after the inventory adjustment if any),
#'   `inventory_adjustment`, `emitted_2020_to_end`, `remaining` (after `data_end`), `bunker_share`,
#'   `remaining_countries`, `overshoot` and `overshoot_countries`, all in GtCO2.
fs_budget <- function(opts, data) {
  b2020 <- data$rcb$budget_gtco2[abs(data$rcb$warming_c - opts$warming) < 1e-9 & data$rcb$likelihood_pct == 50]
  if (length(b2020) != 1) stop("no IPCC budget row for ", opts$warming, " C at 50 %")
  inventory <- identical(opts$landuse, "inventory")
  adjustment <- if (inventory) 170 else 0
  yrs <- 2020:opts$data_end
  lu <- if (inventory) data$co2_landuse_inventory else data$co2_landuse
  fossil_world <- data$co2_fossil[data$co2_fossil$iso3 == "WLD" & data$co2_fossil$year %in% yrs, ]
  luc_world <- lu[lu$iso3 == "WLD" & lu$year %in% yrs, ]
  if (nrow(fossil_world) != length(yrs) || nrow(luc_world) != length(yrs)) {
    stop("global fossil or land-use CO2 missing for some of ", min(yrs), "-", max(yrs))
  }
  emitted <- (sum(fossil_world$mtco2) + sum(luc_world$mtco2)) / 1000
  last <- opts$data_end
  bunkers_last <- sum(data$co2_fossil$mtco2[data$co2_fossil$iso3 %in% c("XIA", "XIS") & data$co2_fossil$year == last])
  global_last <- fossil_world$mtco2[fossil_world$year == last] + luc_world$mtco2[luc_world$year == last]
  share <- bunkers_last / global_last
  budget_2020 <- b2020 - adjustment
  remaining <- budget_2020 - emitted
  o <- if (opts$budget == "overshoot") {
    -data$wg3$net_negative_after_net_zero_gtco2[data$wg3$category == opts$overshoot_category]
  } else 0
  list(budget_2020 = budget_2020, inventory_adjustment = adjustment, emitted_2020_to_end = emitted,
       remaining = remaining, bunker_share = share, remaining_countries = remaining * (1 - share), overshoot = o,
       overshoot_countries = o * (1 - share))
}
