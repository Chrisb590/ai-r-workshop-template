#' Download the raw round goby records
#'
#' Downloads the frozen copy of the round goby records of the USGS
#' Nonindigenous Aquatic Species (NAS) database and saves it, unchanged, to
#' `path`.
#'
#' @param url The URL of the frozen file.
#' @param path Where to write the file, relative to the project root.
#'
#' @return `path`, invisibly.
#' @export
download_data <- function(url, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  utils::download.file(url, path, mode = "wb", quiet = TRUE)
  invisible(path)
}
