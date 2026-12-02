test_that("the processed data give consistent results for every default option set", {
  d <- fs_data()
  res <- fs_run(data = d)
  expect_gt(length(unique(res$iso3)), 190)
  for (k in unique(paste(res$gas, res$warming, res$budget, res$end))) {
    x <- res[paste(res$gas, res$warming, res$budget, res$end) == k, ]
    expect_equal(sum(x$share), 1, tolerance = 1e-9)
  }
  kor <- res[res$iso3 == "KOR" & res$gas == "net_co2" & res$end == "budget" & res$warming == 1.5 &
               res$budget == "within", ]
  expect_equal(nrow(kor), 1)
  # the 2020-2025 global net CO2 is about 250 GtCO2
  b <- fs_budget(fs_options(), d)
  expect_gt(b$emitted_2020_to_end, 230)
  expect_lt(b$emitted_2020_to_end, 270)
})
