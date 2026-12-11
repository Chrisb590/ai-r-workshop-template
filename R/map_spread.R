#' Map the spread of the records over time
#'
#' Maps the records by their coordinates, with one panel per year in
#' `by_years`. Each panel shows every record up to and including that year,
#' so the panels show the spread building up. Records after the last year of
#' `by_years`, and records with no year, are in no panel: their number is
#' reported.
#'
#' @param occurrences The cleaned records, as returned by
#'   [clean_occurrences()].
#' @param by_years The last year of each panel, in increasing order.
#'
#' @return A ggplot.
#' @export
map_spread <- function(occurrences, by_years) {
  if (is.unsorted(by_years, strictly = TRUE)) {
    stop("by_years must be in increasing order, with no year repeated.")
  }
  message(
    "Records in no panel: after ", max(by_years), " ",
    sum(occurrences$year > max(by_years), na.rm = TRUE),
    "; no year ", sum(is.na(occurrences$year))
  )

  # One copy of the records up to each year, labelled by its panel
  panels <- lapply(by_years, function(last_year) {
    occurrences |>
      dplyr::filter(year <= last_year) |>
      dplyr::mutate(panel = paste("Up to", last_year))
  }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(panel = factor(panel, levels = paste("Up to", by_years)))

  ggplot2::ggplot(panels, ggplot2::aes(x = longitude, y = latitude)) +
    ggplot2::geom_point(size = 0.5, alpha = 0.3) +
    ggplot2::facet_wrap(ggplot2::vars(panel)) +
    ggplot2::coord_quickmap() +
    ggplot2::labs(x = "Longitude", y = "Latitude") +
    ggplot2::theme_minimal()
}
