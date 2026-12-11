test_that("clean_occurrences() applies every cleaning rule", {
  # Input: one record for each case the cleaning rules handle
  #   a  full date, ON                         kept
  #   b  year and month, ONT, no status        kept, first day of the month
  #   c  year only, QC                         kept, first day of the year
  #   d  excluded status                       removed
  #   e  same coordinates and date as a        removed (duplicate, a is first)
  #   f  date that cannot be read              kept, with no date, year or month
  #   g  no hybas_id                           kept: no record is removed for
  #                                            having no watershed
  input <- data.frame(
    key = c("a", "b", "c", "d", "e", "f", "g"),
    date = c("2004-7-15", "2004-7", "2004", "2005-1-1", "2004-7-15", "not a date", "2006-3-3"),
    state = c("ON", "ONT", "QC", "MI", "ON", "ON", "ON"),
    status = c("established", NA, "established", "failed", "established", "established", "established"),
    recordType = c("Literature", "Specimen", "Literature", "Literature", "Specimen", "Literature", "Literature"),
    hybas_id = c("h1", "h2", "h3", "h4", "h5", "h6", NA),
    decimalLatitude = c(41.5, 42.0, 45.5, 43.0, 41.5, 44.0, 46.0),
    decimalLongitude = c(-82.5, -83.0, -73.5, -86.0, -82.5, -80.0, -84.0)
  )

  # Expected answer, written by hand from the rules
  expected <- data.frame(
    key = c("a", "b", "c", "f", "g"),
    date = as.Date(c("2004-07-15", "2004-07-01", "2004-01-01", NA, "2006-03-03")),
    year = c(2004L, 2004L, 2004L, NA, 2006L),
    month = c(7L, 7L, NA, NA, 3L),
    state = c("Ontario", "Ontario", "Quebec", "Ontario", "Ontario"),
    status = c("established", NA, "established", "established", "established"),
    record_type = c("Literature", "Specimen", "Literature", "Literature", "Literature"),
    hybas_id = c("h1", "h2", "h3", "h6", NA),
    latitude = c(41.5, 42.0, 45.5, 44.0, 46.0),
    longitude = c(-82.5, -83.0, -73.5, -80.0, -84.0)
  )

  # The cleaning table is printed: check it reports the last rule
  expect_message(
    actual <- clean_occurrences(input, exclude_status = "failed"),
    "Duplicates"
  )
  expect_equal(actual, expected)
})

test_that("clean_occurrences() refuses records with no hybas_id column", {
  # Input: well-formed records, except that the hybas_id column is missing,
  # so no record can be placed in a watershed
  input <- data.frame(
    key = c("a", "b"),
    date = c("2004-7-15", "2005-6-1"),
    state = c("ON", "QC"),
    status = c("established", "established"),
    recordType = c("Literature", "Specimen"),
    decimalLatitude = c(41.5, 45.5),
    decimalLongitude = c(-82.5, -73.5)
  )

  # Expected answer: an error naming the missing column, not a cleaned table
  expect_error(
    suppressMessages(clean_occurrences(input, exclude_status = "failed")),
    "hybas_id"
  )
})
