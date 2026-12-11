#' Summarise the spread of the records across watersheds
#'
#' Counts, for each year, the watersheds (`hybas_id`) first reached that
#' year, and the watersheds reached so far. Records with no watershed or no
#' year are not used, and their number is reported.
#'
#' @param occurrences The cleaned records, as returned by
#'   [clean_occurrences()].
#'
#' @return One row per year from the first record to the last, including
#'   years with no records, ordered by time, with the columns `year`,
#'   `new_watersheds` (the watersheds first reached that year, 0 when none)
#'   and `watersheds` (the watersheds reached so far).
#' @export
summarise_spread <- function(occurrences) {
  message(
    "Records not used: no watershed ", sum(is.na(occurrences$hybas_id)),
    "; no year ", sum(is.na(occurrences$year))
  )
  used <- occurrences |>
    dplyr::filter(!is.na(hybas_id), !is.na(year))

  # The year each watershed was first recorded
  first_records <- used |>
    dplyr::summarise(year = min(year), .by = hybas_id) |>
    dplyr::count(year, name = "new_watersheds")

  # One row per year from the first record to the last, including years with
  # no records; 0 new watersheds when none was reached
  data.frame(year = seq(min(used$year), max(used$year))) |>
    dplyr::left_join(first_records, by = "year") |>
    dplyr::mutate(new_watersheds = dplyr::coalesce(new_watersheds, 0L)) |>
    dplyr::arrange(year) |>
    dplyr::mutate(watersheds = cumsum(new_watersheds))
}
