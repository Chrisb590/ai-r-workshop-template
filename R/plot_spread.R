#' Plot the spread of the records across watersheds, with the fitted curve
#'
#' Shows the number of watersheds reached so far each year as points, and
#' the logistic curve fitted by [fit_spread()], computed at each year and
#' joined by a line:
#'
#' `watersheds = asym / (1 + exp((xmid - year) / scal))`
#'
#' @param spread The spread of the records, as returned by
#'   [summarise_spread()].
#' @param parameters The parameters of the curve, as returned by
#'   [fit_spread()]: one row per parameter, with the columns `parameter` and
#'   `estimate`.
#'
#' @return A ggplot.
#' @export
plot_spread <- function(spread, parameters) {
  estimate <- function(name) parameters$estimate[parameters$parameter == name]
  asym <- estimate("asym")
  xmid <- estimate("xmid")
  scal <- estimate("scal")

  # The curve at each year of spread, joined by a line
  curve <- data.frame(year = spread$year)
  curve$watersheds <- asym / (1 + exp((xmid - curve$year) / scal))

  ggplot2::ggplot(spread, ggplot2::aes(x = year, y = watersheds)) +
    ggplot2::geom_line(data = curve, colour = "grey40") +
    ggplot2::geom_point() +
    ggplot2::labs(x = "Year", y = "Watersheds reached so far") +
    ggplot2::theme_minimal()
}
