test_that("the processed data give consistent results for every default option set", {
  d <- fs_data()
  res <- fs_run(data = d)
  expect_gt(length(unique(res$iso3)), 190)
  key <- paste(res$gas, res$warming, res$budget, res$start, res$end)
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
  expect_equal(nrow(kor), 1)
  # the 2020-2025 global net CO2 is about 250 GtCO2
  b <- fs_budget(fs_options(), d)
  expect_gt(b$emitted_2020_to_end, 230)
  expect_lt(b$emitted_2020_to_end, 270)
})
