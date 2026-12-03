fossil_world <- function(years) sum(10000 + 2000 + 300 + 500 + 5000 + 100 * (years - 2018))

test_that("the AR6 budget is the IPCC value less the 2020-2025 global net CO2 on the bookkeeping basis", {
  d <- toy_data()
  b <- fs_budget(fs_options(warming = 1.5, budget_source = "ar6", landuse = "bookkeeping"), d)
  emitted <- (fossil_world(2020:2025) + 6 * 1950) / 1000
  expect_equal(b$budget_2020, 500)
  expect_equal(b$emitted_2020_to_end, emitted)
  expect_equal(b$remaining, 500 - emitted)
  share <- 800 / fossil_world(2025)
  expect_equal(b$bunker_share, share)
  expect_equal(b$remaining_countries, (500 - emitted) * (1 - share))
})

test_that("the IGCC 2025 budget is the Table 8 value from 2026, with nothing taken off", {
  d <- toy_data()
  b <- fs_budget(fs_options(warming = 1.5, landuse = "bookkeeping"), d)
  expect_equal(b$remaining, 130)
  expect_true(is.na(b$budget_2020))
  expect_equal(fs_budget(fs_options(warming = 2.0, landuse = "bookkeeping"), d)$remaining, 1050)
  expect_equal(fs_options()$budget_source, "igcc2025")
})

test_that("inventory land use lowers the budget by the land-use gap, kept for 2026 and falling to zero", {
  d <- toy_data()
  o <- fs_options(warming = 1.5, start = 2018)
  expect_equal(o$landuse, "inventory")
  expect_equal(o$landuse_gap_end, 2060L)
  expect_equal(fs_options(warming = 2.0)$landuse_gap_end, 2080L)
  b <- fs_budget(o, d)
  gap <- (1950 - 400) / 1000
  yearly <- c(gap, gap * (2060 - 2027:2060) / (2060 - 2026))
  expect_equal(b$inventory_adjustment, sum(yearly))
  expect_equal(b$inventory_adjustment, gap * 17.5)
  expect_equal(b$remaining, 130 - gap * 17.5)
  # aviation and shipping keep their share of the bookkeeping budget; the land-use adjustment is the countries'
  expect_equal(b$remaining_countries, 130 * (1 - b$bunker_share) - gap * 17.5)
  b2 <- fs_budget(fs_options(warming = 1.5, landuse_gap_end = 2040), d)
  expect_equal(b2$inventory_adjustment, gap * (1 + sum((2040 - 2027:2040) / 14)))
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  expect_equal(r$emitted, c(8 * 9500, sum(5000 + 100 * (0:7)) + 8 * 1000, 8 * 2000))
})

test_that("a budget window splits the window total by person-years", {
  d <- toy_data()
  o <- fs_options(warming = 1.8, start = 2018, pop_end = 2050, landuse = "bookkeeping")
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  py <- c(AAA = 1100 * 33, BBB = sum(2000 + 10 * (2018:2050 - 2018)), CCC = 500 * 33)
  expect_equal(r$share, as.numeric(py / sum(py)))
  emitted <- c(AAA = 8 * 9900, BBB = sum(5000 + 100 * (0:7)) + 8 * 2000, CCC = 8 * 2000)
  expect_equal(r$emitted, as.numeric(emitted))
  world <- sum(emitted) + 1000 * fs_budget(o, d)$remaining_countries
  expect_equal(attr(r, "world_total"), world)
  expect_equal(r$remaining, r$share * world - r$emitted)
  expect_equal(sum(r$remaining), 1000 * fs_budget(o, d)$remaining_countries)
})

test_that("debt is the past part of the allocation, so remaining = share x budget - debt", {
  d <- toy_data()
  o <- fs_options(warming = 1.7, start = 2018, landuse = "bookkeeping")
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  b <- 1000 * fs_budget(o, d)$remaining_countries
  expect_equal(r$debt, r$emitted - r$share * sum(r$emitted))
  expect_equal(r$remaining, r$share * b - r$debt)
  expect_equal(sum(r$debt), 0, tolerance = 1e-9)
  p <- fs_share(fs_options(gas = "net_ghg", start = 2018, end = 2025, landuse = "bookkeeping"), d)
  expect_true(fs_check(p))
  expect_equal(p$debt, -p$remaining)
})

test_that("territory population is counted with the country named in iso3_emissions", {
  r <- fs_share(fs_options(single_year = 2025), toy_data())
  expect_equal(r$iso3, c("AAA", "BBB", "CCC"))
  expect_equal(r$share[1], 1100 / (1100 + 2070 + 500))
})

test_that("a territory counted with another country from a given year moves in that year only", {
  d <- toy_data()
  yrs <- 2018:2060
  d$population <- rbind(d$population, data.frame(iso3 = "TTT", country = "T", year = yrs, pop_thousand = 50,
                                                 iso3_emissions = ifelse(yrs >= 2022, "CCC", "TTT")))
  d$co2_fossil <- rbind(d$co2_fossil, data.frame(iso3 = "TTT", year = 2018:2021, mtco2 = 10))
  r <- fs_share(fs_options(gas = "gross_co2", start = 2018, end = 2025), d)
  expect_true(fs_check(r))
  expect_equal(r$emitted[r$iso3 == "TTT"], 40)
  expect_equal(r$emitted[r$iso3 == "CCC"], 8 * 2000)
  py <- c(AAA = 1100 * 8, BBB = sum(2000 + 10 * (0:7)), CCC = 500 * 8 + 50 * 4, TTT = 50 * 4)
  expect_equal(r$share, as.numeric(py / sum(py)))
  # in a window after 2022 the territory has no row of its own
  r2 <- fs_share(fs_options(gas = "gross_co2", start = 2023, end = 2025), d)
  expect_false("TTT" %in% r2$iso3)
  expect_true(fs_check(r2))
})

test_that("a single past year shares that year's emissions by population", {
  d <- toy_data()
  r <- fs_share(fs_options(single_year = 2020, gas = "gross_co2"), d)
  expect_true(fs_check(r))
  pop <- c(1100, 2020, 500)
  e <- c(10000, 5200, 2000)
  expect_equal(r$share, pop / sum(pop))
  expect_equal(r$fair, pop / sum(pop) * sum(e))
  expect_equal(sum(r$remaining), 0)
  expect_equal(r$debt, -r$remaining)
})

test_that("a single future year gives the population share only", {
  r <- fs_share(fs_options(single_year = 2035), toy_data())
  pop <- c(1100, 2000 + 10 * 17, 500)
  expect_equal(r$share, pop / sum(pop))
  expect_true(all(is.na(r$fair)))
})

test_that("gas bases add the right parts", {
  d <- toy_data()
  g <- function(gas, lu = "inventory") fs_share(fs_options(gas = gas, start = 2025, end = 2025, landuse = lu), d)$emitted
  expect_equal(g("gross_co2"), c(10000, 5700, 2000))
  expect_equal(g("net_co2", "bookkeeping"), c(9900, 7700, 2000))
  expect_equal(g("gross_ghg"), c(13000, 5700, 3000))
  expect_equal(g("net_ghg", "bookkeeping"), c(12900, 7700, 3000))
  # national-inventory land use is the default
  expect_equal(g("net_co2"), c(9500, 6700, 2000))
  expect_equal(g("net_ghg"), c(12500, 6700, 3000))
})

test_that("overshoot uses the WGIII C2 amounts: the peak to net zero and the end amount in 2100", {
  d <- toy_data()
  o <- fs_options(budget = "overshoot", budget_source = "ar6", landuse = "bookkeeping", start = 2018)
  b <- fs_budget(o, d)
  emitted <- (fossil_world(2020:2025) + 6 * 1950) / 1000
  expect_equal(b$remaining, 400 - emitted)
  expect_equal(b$overshoot, 720 - 400)
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  expect_equal(r$removal, r$share * 1000 * 320 * (1 - b$bunker_share))
  expect_equal(r$fair_peak, r$fair + r$removal)
  expect_error(fs_options(budget = "overshoot"), "C2")
  expect_error(fs_options(budget = "overshoot", budget_source = "ar6", warming = 1.6), "C2")
  expect_error(fs_options(budget = "overshoot", budget_source = "ar6", overshoot_category = "C1"))
})

test_that("a past window splits the window's emissions by the window's person-years", {
  d <- toy_data()
  r <- fs_share(fs_options(gas = "gross_co2", start = 2020, end = 2023, pop_end = 2060), d)
  years <- 2020:2023
  py <- c(AAA = 1100 * 4, BBB = sum(2000 + 10 * (years - 2018)), CCC = 500 * 4)
  e <- c(AAA = 4 * 10000, BBB = sum(5000 + 100 * (years - 2018)), CCC = 4 * 2000)
  expect_equal(r$share, as.numeric(py / sum(py)))
  expect_equal(r$fair, as.numeric(py / sum(py)) * sum(e))
  expect_equal(r$emitted, as.numeric(e))
  expect_true(all(is.na(r$years_left)))
})

test_that("emissions of a territory go to the country that holds its population", {
  d <- toy_data()
  d$other_gases <- rbind(d$other_gases, data.frame(iso3 = "AAT", year = 2018:2025, mtco2e = 50))
  r <- fs_share(fs_options(gas = "gross_ghg", start = 2025, end = 2025), d)
  expect_equal(r$emitted[r$iso3 == "AAA"], 10000 + 3000 + 50)
})

test_that("years after the end of the data are refused, not counted as zero", {
  d <- toy_data()
  expect_error(fs_share(fs_options(gas = "gross_co2", start = 2020, end = 2028, data_end = 2030), d), "data end")
  expect_error(fs_share(fs_options(single_year = 2028, data_end = 2030), d), "data end")
})

test_that("fs_run records the options of each run", {
  d <- toy_data()
  res <- fs_run(list(fs_options(warming = 1.7, start = 2018), fs_options(gas = "net_ghg", start = 2020, end = 2025),
                     fs_options(single_year = 2030)), d)
  k <- unique(res[, c("gas", "warming", "likelihood_pct", "start", "end", "pop_end", "budget", "budget_source",
                      "landuse_gap_end")])
  expect_equal(nrow(k), 3)
  expect_equal(k$warming, c(1.7, NA, NA))
  expect_equal(k$likelihood_pct, c(50, NA, NA))
  expect_equal(k$end, c("budget", "2025", "2030"))
  expect_equal(k$budget, c("within", NA, NA))
  expect_equal(k$budget_source, c("igcc2025", NA, NA))
  expect_equal(k$landuse_gap_end, c(2068L, NA, NA))
})

test_that("options are checked", {
  expect_silent(fs_options(gas = "gross_co2", start = 1850, end = 2025))
  expect_silent(fs_options(start = 1850, landuse = "bookkeeping"))
  expect_error(fs_options(start = 1850, landuse = "inventory"), "1990")
  expect_error(fs_options(start = 1995.5), "whole year")
  expect_error(fs_options(end = "Budget"), "budget")
  expect_error(fs_options(end = NA), "whole year")
  expect_error(fs_options(gas = "gross_co2"), "only net_co2")
  expect_error(fs_options(warming = 1.55), "warming")
  expect_error(fs_options(start = 1840), "start")
  expect_error(fs_options(end = 2030), "end")
  expect_error(fs_options(budget_source = "ipcc"))
  expect_error(fs_options(data_end = 2024), "IGCC")
  expect_silent(fs_options(data_end = 2024, budget_source = "ar6"))
  expect_error(fs_options(landuse_gap_end = 2026), "landuse_gap_end")
  expect_error(fs_options(landuse_gap_end = 2101), "landuse_gap_end")
  expect_equal(fs_options(landuse_gap_end = 2050)$landuse_gap_end, 2050L)
  expect_equal(fs_options()$likelihood, 50)
})

test_that("the translation table interpolates between the columns", {
  tr <- fs_translate(toy_data()$rcb)
  diag <- tr[tr$ref_warming == tr$warming, ]
  expect_equal(diag$likelihood_pct, rep(50, 6))
  x <- tr[tr$ref_warming == 1.5 & tr$warming == 1.6, ]
  expect_equal(x$likelihood_pct, 67 + (550 - 500) / (550 - 400) * 16)
  expect_equal(tr$label[tr$ref_warming == 1.5 & tr$warming == 2.0], "above 83 %")
  expect_equal(tr$label[tr$ref_warming == 2.0 & tr$warming == 1.5], "below 17 %")
  ti <- fs_translate(toy_data()$igcc)
  expect_equal(ti$likelihood_pct[ti$ref_warming == ti$warming], rep(50, 6))
  expect_equal(ti$likelihood_pct[ti$ref_warming == 1.5 & ti$warming == 1.6], 90)
  expect_equal(ti$label[ti$ref_warming == 2.0 & ti$warming == 1.5], "below 10 %")
})

# a synthetic fs_share() result for the allocation rule
fake_res <- function(e0, r, pop = 1000) {
  res <- data.frame(iso3 = paste0("C", seq_along(e0)), country = "x", emitted_last = e0, remaining = r,
                    population = pop, stringsAsFactors = FALSE)
  attr(res, "options") <- fs_options()
  attr(res, "budget") <- list(remaining_countries = sum(r) / 1000)
  res
}
yrs <- 2026:2100

test_that("a negative remaining allocation is spread evenly over 2026-2100", {
  tg <- fs_targets(fake_res(e0 = c(100, -20), r = c(-1500, -300), pop = 500), years = yrs)
  for (k in c("C1", "C2")) {
    x <- tg[tg$iso3 == k, ]
    r <- c(C1 = -1500, C2 = -300)[[k]]
    expect_equal(x$status[1], "negative")
    expect_equal(x$target, rep(r / 75, 75))
    expect_equal(x$floor[1], r / 75)
    expect_equal(x$floor_t_per_capita[1], r / 75 / 500 * 1000)
    expect_equal(x$deficit[1], -r)
  }
})

test_that("a small positive allocation falls in a straight line from the 2025 level to zero when it runs out", {
  tg <- fs_targets(fake_res(e0 = c(100, 100), r = c(500, 30)), years = yrs)
  for (k in c("C1", "C2")) {
    x <- tg[tg$iso3 == k, ]
    r <- c(C1 = 500, C2 = 30)[[k]]
    expect_equal(x$status[1], "decreasing")
    expect_equal(sum(x$target), r)
    expect_true(all(x$target >= 0))
    pos <- x$target[x$target > 0]
    # a straight line through the 2025 level: equal steps
    expect_equal(diff(c(100, pos)), rep(pos[1] - 100, length(pos)))
    expect_true(all(x$target[(length(pos) + 1):75] == 0))
  }
})

test_that("a larger allocation falls or rises in a straight line to the 2100 level that spends it", {
  tg <- fs_targets(fake_res(e0 = c(100, 100, -20), r = c(5000, 9000, 3000)), years = yrs)
  x1 <- tg[tg$iso3 == "C1", ]
  x2 <- tg[tg$iso3 == "C2", ]
  x3 <- tg[tg$iso3 == "C3", ]
  expect_equal(x1$status[1], "decreasing")
  expect_equal(x2$status[1], "increasing")
  expect_equal(x3$status[1], "increasing")
  for (x in list(list(x1, 100, 5000), list(x2, 100, 9000), list(x3, -20, 3000))) {
    e0 <- x[[2]]; r <- x[[3]]
    end <- e0 + 2 * (r - 75 * e0) / 76
    expect_equal(x[[1]]$target, e0 + (end - e0) * (1:75) / 75)
    expect_equal(sum(x[[1]]$target), r)
  }
  expect_lt(x1$target[75], 100)
  expect_gt(x2$target[75], 100)
})

test_that("the three shapes meet at their boundaries", {
  tg <- fs_targets(fake_res(e0 = rep(100, 4), r = c(37 * 100 * (1 - 1e-9), 37 * 100 * (1 + 1e-9),
                                                     7500 * (1 - 1e-9), 7500)), years = yrs)
  a <- tg$target[tg$iso3 == "C1"]; b <- tg$target[tg$iso3 == "C2"]
  expect_lt(max(abs(a - b)), 1e-4)
  expect_equal(tg$target[tg$iso3 == "C4"], rep(100, 75))
  expect_lt(max(abs(tg$target[tg$iso3 == "C3"] - 100)), 1e-4)
  expect_equal(unique(tg$status[tg$iso3 == "C4"]), "increasing")
  expect_equal(fs_targets(fake_res(e0 = 100, r = 0), years = yrs)$status[1], "negative")
  expect_equal(sort(unique(fs_targets(fake_res(e0 = 100, r = 100))$year)), c(2026, seq(2030, 2100, 5)))
  expect_error(fs_targets(fs_share(fs_options(gas = "gross_co2", start = 2018, end = 2025), toy_data())),
               "budget window")
})

test_that("every country of a real-shaped result gets allocations that add up", {
  d <- toy_data()
  r <- fs_share(fs_options(warming = 1.5, start = 2018, landuse = "bookkeeping"), d)
  tg <- fs_targets(r, years = yrs)
  expect_false(anyNA(tg$status))
  expect_true(all(tg$status %in% c("negative", "decreasing", "increasing")))
  for (i in seq_len(nrow(r))) expect_equal(sum(tg$target[tg$iso3 == r$iso3[i]]), r$remaining[i])
})

test_that("capability weights person-years by F(GDP per person)", {
  d <- toy_data()
  o <- fs_options(modifiers = "capability", gas = "gross_co2", start = 2020, end = 2025, gdp_years = c(2018, 2025))
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  years <- 2020:2025
  pyA <- 1100 * 6; pyB <- sum(2000 + 10 * (years - 2018)); pyC <- 500 * 6
  # CCC has no GDP: it gets the population-weighted world average over gdp_years
  pop_g <- c(A = 1100 * 8, B = sum(2000 + 10 * (2018:2025 - 2018)))
  ybar_world <- (40000 * pop_g[["A"]] + 4000 * pop_g[["B"]]) / sum(pop_g)
  x <- 1 / sqrt(c(40000, 4000, ybar_world))
  w <- x * c(pyA, pyB, pyC)
  expect_equal(r$share, w / sum(w))
  expect_equal(r$gdp_per_capita, c(40000, 4000, ybar_world))
  expect_equal(attr(r, "coverage")$no_gdp, "CCC")
  # the other weight functions and PPP
  r2 <- fs_share(fs_options(modifiers = "capability", gas = "gross_co2", start = 2020, end = 2025, gdp_years = c(2018, 2025),
                            capability_fn = "inv", gdp_basis = "ppp"), d)
  yp <- (50000 * pop_g[["A"]] + 12000 * pop_g[["B"]]) / sum(pop_g)
  w2 <- (1 / c(50000, 12000, yp)) * c(pyA, pyB, pyC)
  expect_equal(r2$share, w2 / sum(w2))
  # debts add up to zero with capability weights too
  expect_equal(sum(r$debt), 0, tolerance = 1e-9)
  # windows before 1990 are refused
  expect_error(fs_options(modifiers = "capability", start = 1850, landuse = "bookkeeping"), "1990")
})

test_that("capability with equal GDP per person gives equal per capita", {
  d <- toy_data()
  d$gdp <- rbind(d$gdp, data.frame(iso3 = "CCC", year = 2018:2025, gdppc_mer = 1, source_mer = "test",
                                   gdppc_ppp = 1, source_ppp = "test"))
  d$gdp$gdppc_mer <- 10000
  a <- fs_share(fs_options(modifiers = "capability", warming = 1.8, start = 2018, gdp_years = c(2018, 2025)), d)
  b <- fs_share(fs_options(warming = 1.8, start = 2018), d)
  expect_equal(a$share, b$share)
  expect_equal(a$remaining, b$remaining)
})

test_that("capability is a modifier of the one rule", {
  expect_error(fs_options(rule = "capability"))
  expect_error(fs_options(modifiers = "need"), "unknown modifier")
  o <- fs_options(modifiers = "capability")
  expect_equal(o$rule, "equal_per_capita")
  expect_equal(o$modifiers, "capability")
  expect_equal(fs_options()$modifiers, character(0))
  d <- toy_data()
  res <- fs_run(list(fs_options(warming = 1.7, start = 2018),
                     fs_options(warming = 1.7, start = 2018, modifiers = "capability", gdp_years = c(2018, 2025))), d)
  expect_setequal(unique(res$modifiers), c("none", "capability"))
  expect_true(all(res$rule == "equal_per_capita"))
})

test_that("the land-use flag is reported on the inventory basis only", {
  d <- toy_data()
  d$co2_landuse_inventory$landuse_flag <- ifelse(d$co2_landuse_inventory$iso3 == "BBB", "test flag", NA)
  r <- fs_share(fs_options(warming = 1.5, start = 2018), d)
  expect_equal(r$landuse_flag, c(NA, "test flag", NA))
  rb <- fs_share(fs_options(warming = 1.5, start = 2018, landuse = "bookkeeping"), d)
  expect_true(all(is.na(rb$landuse_flag)))
})
