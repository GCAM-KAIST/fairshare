#' Check the identities of one `fs_share()` result
#'
#' Shares add up to 1; fair amounts add up to the world total; remaining amounts add up to the remaining budget for
#' countries (a budget window) or to zero (a past window or past year); debts add up to zero.
#'
#' @param res A result of `fs_share()`.
#' @param tol Relative tolerance.
#' @return `TRUE` invisibly; stops with a message naming the failed identity.
fs_check <- function(res, tol = 1e-9) {
  opts <- attr(res, "options")
  world <- attr(res, "world_total")
  bud <- attr(res, "budget")
  near <- function(a, b, scale) abs(a - b) <= tol * max(1, abs(scale))
  fail <- character(0)
  if (!near(sum(res$share), 1, 1)) fail <- c(fail, "shares do not add up to 1")
  if (!is.na(world)) {
    if (!near(sum(res$fair), world, world)) fail <- c(fail, "fair amounts do not add up to the world total")
    target <- if (is.null(bud)) 0 else 1000 * bud$remaining_countries
    if (!near(sum(res$remaining), target, world)) fail <- c(fail, "remaining amounts do not add up to the remaining budget")
  }
  if (any(!is.na(res$debt)) && !near(sum(res$debt, na.rm = TRUE), 0, sum(abs(res$emitted), na.rm = TRUE))) {
    fail <- c(fail, "debts do not add up to zero")
  }
  if (length(fail)) stop(paste(fail, collapse = "; "))
  invisible(TRUE)
}
