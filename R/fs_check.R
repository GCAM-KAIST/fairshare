#' Check the identities of one `fs_share()` result
#'
#' Shares add up to 1; fair amounts add up to the world total; remaining amounts add up to the remaining budget for
#' countries (a budget window) or to zero (a past window or past year); debts add up to zero; and for every country
#' remaining = share x the remaining budget for countries - debt (zero budget for a past window or past year).
#'
#' @param res A result of `fs_share()`.
#' @param tol Relative tolerance.
#' @return `TRUE` invisibly; stops with a message naming the failed identity.
fs_check <- function(res, tol = 1e-9) {
  world <- attr(res, "world_total")
  bud <- attr(res, "budget")
  near <- function(a, b, scale) abs(a - b) <= tol * max(1, abs(scale))
  fail <- character(0)
  if (!near(sum(res$share), 1, 1)) fail <- c(fail, "shares do not add up to 1")
  if (!is.na(world)) {
    b <- if (is.null(bud)) 0 else 1000 * bud$remaining_countries
    if (!near(sum(res$fair), world, world)) fail <- c(fail, "fair amounts do not add up to the world total")
    if (!near(sum(res$remaining), b, world)) fail <- c(fail, "remaining amounts do not add up to the remaining budget")
    if (!near(sum(res$debt), 0, sum(abs(res$emitted)))) fail <- c(fail, "debts do not add up to zero")
    if (any(!near(res$remaining, res$share * b - res$debt, world))) {
      fail <- c(fail, "remaining is not share x budget - debt")
    }
  }
  if (length(fail)) stop(paste(fail, collapse = "; "))
  invisible(TRUE)
}
