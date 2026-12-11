#' Fit a logistic curve to the spread of the records across watersheds
#'
#' Fits the number of watersheds reached so far (`watersheds`) against
#' `year` with a logistic curve:
#'
#' `watersheds = asym / (1 + exp((xmid - year) / scal))`
#'
#' The curve is fitted by nonlinear least squares ([stats::nls()]) with the
#' self-starting model [stats::SSlogis()], so no starting values are needed.
#'
#' @param spread The spread of the records, as returned by
#'   [summarise_spread()].
#'
#' @return One row per parameter, with the columns `parameter`, `estimate`
#'   and `std_error`. The parameters are `asym`, the number of watersheds the
#'   count levels off at; `xmid`, the year the spread was the fastest (when
#'   half of `asym` is reached); and `scal`, the pace of the rise, in years:
#'   the smaller, the faster.
#' @export
fit_spread <- function(spread) {
  fit <- stats::nls(
    watersheds ~ stats::SSlogis(year, asym, xmid, scal),
    data = spread
  )
  coefficients <- summary(fit)$coefficients

  data.frame(
    parameter = rownames(coefficients),
    estimate = coefficients[, "Estimate"],
    std_error = coefficients[, "Std. Error"],
    row.names = NULL
  )
}
