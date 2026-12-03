#' Read the processed input tables
#'
#' @param dir Folder holding the processed tables; by default the package's `extdata` folder.
#' @return A list with `population` (iso3, country, year, pop_thousand, source, iso3_emissions; 1850-2100),
#'   `co2_fossil` (iso3, year, mtco2),
#'   `co2_landuse` (iso3, year, mtco2, n_models; bookkeeping models), `co2_landuse_inventory` (iso3, year, mtco2,
#'   source, landuse_flag; national inventories, 1990-2025), `other_gases` (iso3, year, mtco2e), `gdp` (iso3, year,
#'   gdppc_mer, source_mer, gdppc_ppp, source_ppp; 1990-2024), `igcc` (Indicators of Global Climate Change 2025,
#'   Table 8, from 1 January 2026), `rcb` (IPCC AR6 WGI Table 5.8, from 1 January 2020) and `wg3` (IPCC AR6 WGIII
#'   Table SPM.2).
fs_data <- function(dir = system.file("extdata", package = "fairshare")) {
  rd <- function(f, ...) readr::read_csv(file.path(dir, f), show_col_types = FALSE, progress = FALSE, ...)
  list(
    population  = rd("population.csv.gz"),
    co2_fossil  = rd("co2_fossil.csv.gz"),
    co2_landuse = rd("co2_landuse.csv.gz"),
    co2_landuse_inventory = rd("co2_landuse_inventory.csv.gz"),
    other_gases = rd("other_gases.csv.gz"),
    gdp         = rd("gdp.csv.gz"),
    igcc        = rd("igcc2025_table_8.csv"),
    rcb         = rd("ipcc_ar6_wg1_table_5_8.csv"),
    wg3         = rd("ipcc_ar6_wg3_table_spm2.csv")
  )
}
