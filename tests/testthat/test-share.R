test_that("the budget is the IPCC value less the 2020-2025 global net CO2", {
  d <- toy_data()
  b <- fs_budget(fs_options(warming = 1.5, landuse = "bookkeeping"), d)
  emitted <- (6 * (10000 + 2000 + 300 + 500) + sum(5000 + 100 * (2020:2025 - 2018)) + 6 * 1950) / 1000
  expect_equal(b$budget_2020, 500)
  expect_equal(b$emitted_2020_to_end, emitted)
  expect_equal(b$remaining, 500 - emitted)
  share <- 800 / (10000 + 5700 + 2000 + 800 + 1950)
  expect_equal(b$bunker_share, share)
  expect_equal(b$remaining_countries, (500 - emitted) * (1 - share))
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

test_that("territory population is counted with the country named in iso3_emissions", {
  r <- fs_share(fs_options(single_year = 2025), toy_data())
  expect_equal(r$iso3, c("AAA", "BBB", "CCC"))
  expect_equal(r$share[1], 1100 / (1100 + 2070 + 500))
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

test_that("year-by-year debts add up to zero and match a direct calculation", {
  d <- toy_data()
  r <- fs_share(fs_options(gas = "net_ghg", start = 2018, end = 2025, landuse = "bookkeeping"), d)
  expect_true(fs_check(r))
  expect_equal(sum(r$debt), 0, tolerance = 1e-9)
  years <- 2018:2025
  eA <- 10000 - 100 + 3000
  eB <- 5000 + 100 * (years - 2018) + 2000
  eC <- 2000 + 1000
  popB <- 2000 + 10 * (years - 2018)
  world <- eA + eB + eC
  debtA <- sum(eA - world * 1100 / (1100 + popB + 500))
  expect_equal(r$debt[r$iso3 == "AAA"], debtA)
  expect_equal(sum(r$remaining), 0)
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

test_that("overshoot adds the WGIII net-negative amount before the peak and as a removal", {
  d <- toy_data()
  o <- fs_options(warming = 1.5, budget = "overshoot", overshoot_category = "C2", start = 2018)
  r <- fs_share(o, d)
  b <- fs_budget(o, d)
  expect_equal(b$overshoot, 360)
  expect_equal(r$removal, r$share * 1000 * 360 * (1 - b$bunker_share))
  expect_equal(r$fair_peak, r$fair + r$removal)
  within <- fs_share(fs_options(warming = 1.5, start = 2018), d)
  expect_equal(r$remaining, within$remaining)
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
  k <- unique(res[, c("gas", "warming", "likelihood_pct", "start", "end", "pop_end", "budget")])
  expect_equal(nrow(k), 3)
  expect_equal(k$warming, c(1.7, NA, NA))
  expect_equal(k$likelihood_pct, c(50, NA, NA))
  expect_equal(k$end, c("budget", "2025", "2030"))
  expect_equal(k$budget, c("within", NA, NA))
})

test_that("inventory land use lowers the budget by 170 GtCO2 and is counted on the same basis", {
  d <- toy_data()
  o <- fs_options(warming = 1.5, landuse = "inventory", start = 2018)
  b <- fs_budget(o, d)
  fossil_world <- 6 * (10000 + 2000 + 300 + 500) + sum(5000 + 100 * (2020:2025 - 2018))
  expect_equal(b$inventory_adjustment, 170)
  expect_equal(b$budget_2020, 500 - 170)
  expect_equal(b$emitted_2020_to_end, (fossil_world + 6 * 400) / 1000)
  expect_equal(b$bunker_share, 800 / (10000 + 5700 + 2000 + 800 + 400))
  r <- fs_share(o, d)
  expect_true(fs_check(r))
  expect_equal(r$emitted, c(8 * 9500, sum(5000 + 100 * (0:7)) + 8 * 1000, 8 * 2000))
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
  expect_equal(fs_options()$likelihood, 50)
})

test_that("the translation table interpolates between the IPCC columns", {
  tr <- fs_translate(toy_data()$rcb)
  diag <- tr[tr$ref_warming == tr$warming, ]
  expect_equal(diag$likelihood_pct, rep(50, 6))
  x <- tr[tr$ref_warming == 1.5 & tr$warming == 1.6, ]
  expect_equal(x$likelihood_pct, 67 + (550 - 500) / (550 - 400) * 16)
  expect_equal(tr$label[tr$ref_warming == 1.5 & tr$warming == 2.0], "above 83 %")
  expect_equal(tr$label[tr$ref_warming == 2.0 & tr$warming == 1.5], "below 17 %")
})

test_that("five-yearly targets decline exponentially and add up to the remaining fair share", {
  d <- toy_data()
  d$rcb$budget_gtco2[d$rcb$warming_c == 2.0 & d$rcb$likelihood_pct == 50] <- 5000
  r <- fs_share(fs_options(warming = 2.0, start = 2018, landuse = "bookkeeping"), d)
  tg <- fs_targets(r)
  expect_equal(sort(unique(tg$year)), seq(2030, 2100, 5))
  for (i in seq_len(nrow(r))) {
    x <- tg[tg$iso3 == r$iso3[i], ]
    if (r$remaining[i] > 0) {
      k <- r$emitted_last[i] / r$remaining[i]
      expect_equal(x$target, r$emitted_last[i] * exp(-k * (x$year - 2025)))
      # the integral of the decline from 2025 on equals the remaining fair share
      f <- function(t) r$emitted_last[i] * exp(-k * (t - 2025))
      expect_equal(stats::integrate(f, 2025, 2025 + 40 / k)$value, r$remaining[i] * (1 - exp(-40)), tolerance = 1e-6)
      expect_equal(x$status[1], "decline")
    } else {
      expect_equal(x$to_buy[1], -r$remaining[i])
      expect_equal(x$status[1], "debt")
    }
  }
  expect_error(fs_targets(fs_share(fs_options(gas = "gross_co2", start = 2018, end = 2025), d)), "budget window")
})

test_that("a debt country moves to a constant floor by 2030 that pays the debt by 2100", {
  d <- toy_data()
  d$rcb$budget_gtco2[d$rcb$warming_c == 1.5 & d$rcb$likelihood_pct == 50] <- 125
  r <- fs_share(fs_options(warming = 1.5, start = 2018, landuse = "bookkeeping"), d)
  tg <- fs_targets(r)
  debt <- r$iso3[r$remaining <= 0]
  expect_gt(length(debt), 0)
  for (c in debt) {
    i <- which(r$iso3 == c)
    x <- tg[tg$iso3 == c, ]
    L <- x$floor[1]
    expect_lt(L, 0)
    kd <- log(100) / 5
    f <- function(t) L + (r$emitted_last[i] - L) * exp(-kd * (t - 2025))
    # emissions from 2025 to 2100 add up to the (negative) remaining fair share
    expect_equal(stats::integrate(f, 2025, 2100)$value, r$remaining[i], tolerance = 1e-6)
    # 99 % of the gap to the floor is closed by 2030
    expect_equal((x$target[x$year == 2030] - L) / (r$emitted_last[i] - L), 0.01, tolerance = 1e-9)
    expect_equal(x$target, f(x$year))
    expect_equal(x$floor_t_per_capita[1], L / r$population[i] * 1000)
  }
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
