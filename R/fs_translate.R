#' Likelihood translation table
#'
#' For each reference warming level, the IPCC budget at 50 % likelihood is held fixed, and the table gives the
#' likelihood at which that same budget keeps warming below each other level. Likelihoods are interpolated linearly
#' between the IPCC columns (17, 33, 50, 67, 83 %); outside that range the table says "below 17 %" or
#' "above 83 %" and gives no number.
#'
#' @param rcb IPCC AR6 WGI Table 5.8 as read by `fs_data()`.
#' @param warming Warming levels for rows and columns.
#' @return A data frame: `ref_warming`, `budget_gtco2`, `warming`, `likelihood_pct` (NA outside 17-83 %), `label`.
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
