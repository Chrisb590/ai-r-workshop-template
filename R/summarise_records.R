#' Summarise the records by year, status and record type
#'
#' Counts the cleaned records for each combination of year, status and
#' record type found in the data. Combinations with no records are not
#' added. A missing status is kept as its own group (`NA`), not dropped.
#'
#' @param occurrences The cleaned records, as returned by
#'   [clean_occurrences()].
#'
#' @return One row per year, status and record type found, with the columns
#'   `year`, `status`, `record_type` and `records`, the number of records.
#' @export
summarise_records <- function(occurrences) {
  occurrences |>
    dplyr::count(year, status, record_type, name = "records")
}
