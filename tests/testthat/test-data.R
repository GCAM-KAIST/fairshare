test_that("the processed data give consistent results for every default option set", {
  d <- fs_data()
  res <- fs_run(data = d)
  expect_gt(length(unique(res$iso3)), 190)
  key <- paste(res$gas, res$landuse, res$budget_source, res$warming, res$budget, res$start, res$end)
  for (k in unique(key)) {
    expect_equal(sum(res$share[key == k]), 1, tolerance = 1e-9)
  }
  # windows from 1850 run for every gas basis
  expect_setequal(unique(res$gas[res$start == 1850 & res$end == "2025"]),
                  c("net_co2", "gross_co2", "net_ghg", "gross_ghg"))
  # population covers 1850-2100 for every country
  expect_true(all(table(d$population$iso3) == length(1850:2100)))
  kor <- res[res$iso3 == "KOR" & res$gas == "net_co2" & res$end == "budget" & res$warming %in% 1.5 &
               res$budget %in% "within" & res$start == 1990, ]
  expect_equal(nrow(kor), 4)
  expect_setequal(paste(kor$budget_source, kor$landuse),
                  c("igcc2025 inventory", "igcc2025 bookkeeping", "ar6 inventory", "ar6 bookkeeping"))
  # the IGCC 2025 budget at 1.5 C is 130 GtCO2 from 2026; the inventory basis takes off the land-use gap
  b <- fs_budget(fs_options(landuse = "bookkeeping"), d)
  expect_equal(b$remaining, 130)
  bi <- fs_budget(fs_options(), d)
  expect_gt(bi$inventory_adjustment, 100)
  expect_equal(bi$remaining, 130 - bi$inventory_adjustment)
  # the 2020-2025 global net CO2 (bookkeeping) is about 250 GtCO2
  expect_gt(b$emitted_2020_to_end, 230)
  expect_lt(b$emitted_2020_to_end, 270)
  # every country gets a path
  tg <- fs_targets(fs_share(fs_options(), d))
  expect_false(anyNA(tg$status))
  # Taiwan is named Taiwan
  expect_equal(unique(d$population$country[d$population$iso3 == "TWN"]), "Taiwan")
})
