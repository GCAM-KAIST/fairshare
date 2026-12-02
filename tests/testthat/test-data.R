test_that("the processed data give consistent results for every default option set", {
  d <- fs_data()
  res <- fs_run(data = d)
  expect_gt(length(unique(res$iso3)), 190)
  key <- paste(res$gas, res$landuse, res$warming, res$budget, res$start, res$end)
  for (k in unique(key)) {
    expect_equal(sum(res$share[key == k]), 1, tolerance = 1e-9)
  }
  # windows from 1850 run for every gas basis
  expect_setequal(unique(res$gas[res$start == 1850 & res$end == "2025"]),
                  c("net_co2", "gross_co2", "net_ghg", "gross_ghg"))
  # population covers 1850-2100 for every country
  expect_true(all(table(d$population$iso3) == length(1850:2100)))
  kor <- res[res$iso3 == "KOR" & res$gas == "net_co2" & res$end == "budget" & res$warming == 1.5 &
               res$budget == "within" & res$start == 1990, ]
  expect_equal(nrow(kor), 2)
  expect_setequal(kor$landuse, c("bookkeeping", "inventory"))
  # the inventory budget after 2025 is the IPCC budget less 170 GtCO2, less inventory-basis 2020-2025 emissions
  bi <- fs_budget(fs_options(landuse = "inventory"), d)
  expect_equal(bi$budget_2020, 330)
  expect_lt(bi$emitted_2020_to_end, fs_budget(fs_options(landuse = "bookkeeping"), d)$emitted_2020_to_end)
  # the 2020-2025 global net CO2 is about 250 GtCO2
  b <- fs_budget(fs_options(landuse = "bookkeeping"), d)
  expect_gt(b$emitted_2020_to_end, 230)
  expect_lt(b$emitted_2020_to_end, 270)
})
