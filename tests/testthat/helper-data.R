# A small synthetic data set: three countries, one territory counted in country A, years 2018-2060.
toy_data <- function() {
  years <- 2018:2060
  pop <- rbind(
    data.frame(iso3 = "AAA", country = "A", year = years, pop_thousand = 1000, iso3_emissions = "AAA"),
    data.frame(iso3 = "AAT", country = "A territory", year = years, pop_thousand = 100, iso3_emissions = "AAA"),
    data.frame(iso3 = "BBB", country = "B", year = years, pop_thousand = 2000 + 10 * (years - 2018),
               iso3_emissions = "BBB"),
    data.frame(iso3 = "CCC", country = "C", year = years, pop_thousand = 500, iso3_emissions = "CCC")
  )
  hy <- 2018:2025
  fossil <- rbind(
    data.frame(iso3 = "AAA", year = hy, mtco2 = 10000),
    data.frame(iso3 = "BBB", year = hy, mtco2 = 5000 + 100 * (hy - 2018)),
    data.frame(iso3 = "CCC", year = hy, mtco2 = 2000),
    data.frame(iso3 = "XIA", year = hy, mtco2 = 300),
    data.frame(iso3 = "XIS", year = hy, mtco2 = 500)
  )
  world <- stats::aggregate(mtco2 ~ year, data = fossil, FUN = sum)
  fossil <- rbind(fossil, data.frame(iso3 = "WLD", year = world$year, mtco2 = world$mtco2))
  landuse <- rbind(
    data.frame(iso3 = "AAA", year = hy, mtco2 = -100, n_models = 3),
    data.frame(iso3 = "BBB", year = hy, mtco2 = 2000, n_models = 3),
    data.frame(iso3 = "WLD", year = hy, mtco2 = 1950, n_models = 3)
  )
  landuse_inventory <- rbind(
    data.frame(iso3 = "AAA", year = hy, mtco2 = -500, source = "test"),
    data.frame(iso3 = "BBB", year = hy, mtco2 = 1000, source = "test"),
    data.frame(iso3 = "WLD", year = hy, mtco2 = 400, source = NA)
  )
  other <- rbind(
    data.frame(iso3 = "AAA", year = hy, mtco2e = 3000),
    data.frame(iso3 = "CCC", year = hy, mtco2e = 1000)
  )
  gdp <- rbind(
    data.frame(iso3 = "AAA", year = hy, gdppc_mer = 40000, source_mer = "test", gdppc_ppp = 50000, source_ppp = "test"),
    data.frame(iso3 = "BBB", year = hy, gdppc_mer = 4000, source_mer = "test", gdppc_ppp = 12000, source_ppp = "test")
  )
  list(population = pop, co2_fossil = fossil, co2_landuse = landuse, co2_landuse_inventory = landuse_inventory,
       other_gases = other, gdp = gdp,
       igcc = utils::read.csv(system.file("extdata", "igcc2025_table_8.csv", package = "fairshare")),
       rcb = utils::read.csv(system.file("extdata", "ipcc_ar6_wg1_table_5_8.csv", package = "fairshare")),
       wg3 = utils::read.csv(system.file("extdata", "ipcc_ar6_wg3_table_spm2.csv", package = "fairshare")))
}
