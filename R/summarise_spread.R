#' Summarise the spread of the records across watersheds
#'
#' Counts, for each year, the watersheds (`hybas_id`) first reached that
#' year, and the watersheds reached so far. Records with no `hybas_id` cannot
#' be placed in a watershed: they are not counted, and their number is
#' reported.
#'
#' @param cleaned The cleaned records, as returned by [clean_occurrences()].
#'
#' @return One row per year from the first to the last year with records,
#'   including years with no records, ordered by time, with the columns `year`,
#'   `new_watersheds` (the watersheds first reached that year, 0 when none)
#'   and `watersheds` (the watersheds reached so far).
#' @export
summarise_spread <- function(cleaned) {
  message(
    "Records without hybas_id, not counted in the watersheds: ",
    sum(is.na(cleaned$hybas_id))
  )

  # The year each watershed was first recorded
  first_records <- cleaned |>
    dplyr::filter(!is.na(hybas_id)) |>
    dplyr::summarise(year = min(year), .by = hybas_id) |>
    dplyr::count(year, name = "new_watersheds")

  # One row per year from the first to the last, including years with no
  # records; 0 new watersheds when none was reached
  data.frame(year = seq(min(cleaned$year), max(cleaned$year))) |>
    dplyr::left_join(first_records, by = "year") |>
    dplyr::mutate(new_watersheds = dplyr::coalesce(new_watersheds, 0L)) |>
    dplyr::arrange(year) |>
    dplyr::mutate(watersheds = cumsum(new_watersheds))
}
