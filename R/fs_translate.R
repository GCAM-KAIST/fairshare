#' Likelihood translation table
#'
#' For each reference warming level, the budget at 50 % likelihood is held fixed, and the table gives the
#' likelihood at which that same budget keeps warming below each other level. Likelihoods are interpolated linearly
#' between the columns of the budget table (IGCC 2025: 10, 17, 33, 50, 67, 83, 90 %; IPCC AR6: 17, 33, 50, 67,
#' 83 %); outside the columns the table says "below" or "above" the outermost column and gives no number. The
#' likelihoods cover the uncertainty in the transient climate response to cumulative CO2 emissions (TCRE) only, not
#' the warming after net zero or the choices about non-CO2 emissions.
#'
#' @param rcb A budget table as read by `fs_data()`: `igcc` (IGCC 2025 Table 8) or `rcb` (IPCC AR6 WGI Table 5.8).
#' @param warming Warming levels for rows and columns.
#' @return A data frame: `ref_warming`, `budget_gtco2`, `warming`, `likelihood_pct` (NA outside the columns),
#'   `label`.
fs_translate <- function(rcb, warming = seq(1.5, 2.0, 0.1)) {
  warming <- round(warming, 1)
  rows <- list()
  for (ref in warming) {
    b <- rcb$budget_gtco2[abs(rcb$warming_c - ref) < 1e-9 & rcb$likelihood_pct == 50]
    for (w in warming) {
      x <- rcb[abs(rcb$warming_c - w) < 1e-9, ]
      x <- x[order(x$likelihood_pct), ]
      p <- x$likelihood_pct
      v <- x$budget_gtco2
      lik <- NA_real_
      if (b > v[1]) {
        lab <- paste0("below ", p[1], " %")
      } else if (b < v[length(v)]) {
        lab <- paste0("above ", p[length(p)], " %")
      } else {
        lik <- stats::approx(rev(v), rev(p), xout = b, ties = "ordered")$y
        lab <- paste0(format(round(lik), nsmall = 0), " %")
      }
      rows[[length(rows) + 1]] <- data.frame(ref_warming = ref, budget_gtco2 = b, warming = w,
                                             likelihood_pct = lik, label = lab)
    }
  }
  do.call(rbind, rows)
}
