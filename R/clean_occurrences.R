#' Clean the round goby records
#'
#' Applies the cleaning rules in order, and reports how many records each
#' rule removes:
#'
#' 1. `date` becomes a Date. Partial dates are kept: a year and month
#'    (`2004-7`) is set to the first day of the month, a year (`2004`) to the
#'    first day of the year. `year` comes from the date; `month` too when the
#'    date gives one, otherwise it is missing.
#' 2. Province codes are written in full: `ON` and `ONT` become Ontario, `QC`
#'    becomes Quebec.
#' 3. Records whose status is in `exclude_status` are removed. Records with
#'    no status are kept, and their status stays missing.
#' 4. Records with the same coordinates and date are duplicates: only the
#'    first is kept.
#' 5. Records with no year (a date that could not be read, or none) are
#'    removed.
#' 6. Records with no watershed (`hybas_id`) are removed.
#'
#' @param occurrences The records as read, every column as text except
#'   `decimalLatitude` and `decimalLongitude`.
#' @param exclude_status The statuses to remove.
#'
#' @return One row per record kept, with the columns `key`, `date`, `year`,
#'   `month`, `state`, `status`, `record_type`, `hybas_id`, `latitude` and
#'   `longitude`.
#' @export
clean_occurrences <- function(occurrences, exclude_status) {
  # Records left at the start and after each rule
  n <- nrow(occurrences)

  # 1. Dates
  date_text <- occurrences$date
  year_only <- grepl("^[0-9]{4}$", date_text)
  year_month <- grepl("^[0-9]{4}-[0-9]{1,2}$", date_text)
  date_text[year_only] <- paste0(date_text[year_only], "-1-1")
  date_text[year_month] <- paste0(date_text[year_month], "-1")
  occurrences <- occurrences |>
    dplyr::mutate(
      date = as.Date(date_text, format = "%Y-%m-%d"),
      year = as.integer(format(date, "%Y")),
      month = dplyr::if_else(year_only, NA_integer_, as.integer(format(date, "%m")))
    )
  n <- c(n, nrow(occurrences))
  message(
    "  set to the first day of the month: ", sum(year_month),
    "; of the year: ", sum(year_only),
    "; dates that could not be read: ", sum(is.na(occurrences$date))
  )

  # 2. Provinces in full
  occurrences <- occurrences |>
    dplyr::mutate(
      state = dplyr::if_else(state %in% c("ON", "ONT"), "Ontario", state),
      state = dplyr::if_else(state %in% "QC", "Quebec", state)
    )
  n <- c(n, nrow(occurrences))

  # 3. Excluded statuses (a missing status is not in exclude_status, so kept)
  occurrences <- occurrences |>
    dplyr::filter(!(status %in% exclude_status))
  n <- c(n, nrow(occurrences))

  # 4. Duplicates: same coordinates and date, the first is kept
  occurrences <- occurrences |>
    dplyr::distinct(decimalLatitude, decimalLongitude, date, .keep_all = TRUE)
  n <- c(n, nrow(occurrences))

  # 5. No year
  occurrences <- occurrences |>
    dplyr::filter(!is.na(year))
  n <- c(n, nrow(occurrences))

  # 6. No watershed
  occurrences <- occurrences |>
    dplyr::filter(!is.na(hybas_id))
  n <- c(n, nrow(occurrences))

  # Report how many records each rule removes
  removed <- data.frame(
    Rule = c("Dates", "Provinces", "Excluded statuses", "Duplicates",
             "No year", "No watershed"),
    Removed = -diff(n),
    `Records left` = n[-1],
    check.names = FALSE
  )
  message(paste(utils::capture.output(print(removed, row.names = FALSE)), collapse = "\n"))

  occurrences |>
    dplyr::select(
      key, date, year, month, state, status,
      record_type = recordType, hybas_id,
      latitude = decimalLatitude, longitude = decimalLongitude
    )
}
